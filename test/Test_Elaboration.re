open Alcotest;
open Language;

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

let dhexp_of_uexp = u => {
  let (_, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), u);
  elab;
};
let assert_elab_ids_present = u => {
  let (info_map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), u);
  let _ =
    Grammar.map_exp_annotation(
      ({ ids, _ }: IdTagged.IdTag.t) => {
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
let adt_node_ids = exp => {
  let ids = ref([]);
  let rec go = (e: Exp.t) =>
    switch (e.term) {
    | Constructor(_, _) => ids := [Exp.rep_id(e), ...ids^]
    | Ap(_, fn, arg) =>
      switch (Exp.ctr_name(fn)) {
      | Some(_) => ids := [Exp.rep_id(e), ...ids^]
      | None => ()
      };
      go(fn);
      go(arg);
    | Tuple(es) =>
      ids := [Exp.rep_id(e), ...ids^];
      List.iter(~f=go, es);
    | ListLit(es) => List.iter(~f=go, es)
    | TupLabel(label, body) =>
      go(label);
      go(body);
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
    | TupleExtension(e1, e2)
    | Dot(e1, e2) =>
      go(e1);
      go(e2);
    | UnOp(_, e)
    | Parens(e)
    | Projector(_, e)
    | Asc(e, _)
    | Use(_, e)
    | ProofObject(e)
    | Closure(_, e) => go(e)
    | Deferral(_) => ()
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
      List.iter(~f=go, es);
    | _ => ()
    };
  go(exp);
  List.rev(ids^);
};
let alco_check = dhexp_typ |> Alcotest.check;

module PlainTests = {
  open IdTagged.FreshGrammar;

  let parse_exp = (s: string) => {
    switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
    | Some(e) => e
    | None => Alcotest.fail("Failed to parse expression: " ++ s)
    };
  };

  let statics_info = source => {
    let (info, _) =
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Int)),
        parse_exp(source),
      );
    Id.Map.data(info);
  };

  let u1: Exp.t = Exp.int(8);
  let single_integer = () =>
    alco_check("Integer literal 8", u1, dhexp_of_uexp(u1));

  let u2: Exp.t = Exp.empty_hole();
  let empty_hole = () => alco_check("Empty hole", u2, dhexp_of_uexp(u2));

  let u3: Exp.t = Exp.(parens(var("y")));

  let free_var = () => alco_check("free variable", u3, dhexp_of_uexp(u3));

  let u4: Exp.t =
    Exp.(
      let_(
        Pat.(tuple([var("a"), var("b")])),
        tuple([int(4), int(6)]),
        bin_op(Int(Minus), var("a"), var("b")),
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
      fn(Pat.var("x"), bin_op(Int(Plus), int(4), int(5)), None, None)
    );

  let f' =
    Exp.(
      fn(
        Pat.var("x"),
        bin_op(Int(Plus), int(4), int(5)),
        Some(Typ.unknown(Hole(EmptyHole))),
        None,
      )
    );
  let unapplied_function = () =>
    alco_check("A function", f', dhexp_of_uexp(f));

  let u7: Exp.t = Exp.(ap(Forward, f, var("y")));

  let d7: Exp.t = Exp.(ap(Forward, f', var("y")));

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
          (Pat.bool(true), asc(int(24), Typ.unknown(Internal))),
          (Pat.bool(false), asc(bool(false), Typ.unknown(Internal))),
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
        Pat.(asc(var("f"), Typ.arrow(Typ.int(), Typ.int()))),
        fn(
          Pat.var("x"),
          bin_op(Int(Plus), int(1), var("x")),
          None,
          None,
        ),
        int(55),
      )
    );

  let d9: Exp.t =
    Exp.(
      let_(
        Pat.(asc(var("f"), Typ.arrow(Typ.int(), Typ.int()))),
        fn(
          Pat.var("x"),
          bin_op(Int(Plus), int(1), var("x")),
          Some(Typ.int()),
          Some("f"),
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
          var("string_sub"),
          [string("hello"), int(1), deferral(InAp)],
        )
      ),
      dhexp_of_uexp(
        Exp.(
          deferred_ap(
            var("string_sub"),
            [string("hello"), int(1), deferral(InAp)],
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
            var("string_sub"),
            [string("hello"), int(1), deferral(InAp)],
          ),
          int(2),
        )
      ),
      dhexp_of_uexp(
        Exp.(
          ap(
            Forward,
            deferred_ap(
              var("string_sub"),
              [string("hello"), int(1), deferral(InAp)],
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
          deferred_ap(
            empty_hole(),
            [deferral(InAp), deferral(InAp), int(3)],
          ),
          tuple([float(1.), bool(true)]),
        )
      ),
      Exp.(
        dhexp_of_uexp(
          ap(
            Forward,
            deferred_ap(
              empty_hole(),
              [deferral(InAp), deferral(InAp), int(3)],
            ),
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
          prod([
            tup_label(label("street"), string()),
            tup_label(label("city"), string()),
            tup_label(label("state"), string()),
            tup_label(label("zipcode"), int()),
          ]),
        )
      );

    let full_labeled_tuple_program: Exp.t =
      Exp.(
        let_(
          Pat.(asc(var("add"), typ)),
          parens(
            tuple([
              string("123 Maple St"),
              string("Ann Arbor"),
              string("MI"),
              int(48103),
            ]),
          ),
          var("add"),
        )
      );

    alco_check(
      "Labeled Tuple label introduction",
      Exp.(
        let_(
          Pat.(asc(var("add"), typ)),
          tuple([
            tup_label(label("street"), string("123 Maple St")),
            tup_label(label("city"), string("Ann Arbor")),
            tup_label(label("state"), string("MI")),
            tup_label(label("zipcode"), int(48103)),
          ]),
          var("add"),
        )
      ),
      dhexp_of_uexp(full_labeled_tuple_program),
    );
  };

  let singleton_labeled_tuple = () =>
    Exp.(
      alco_check(
        "Singleton Labeled Tuple",
        tuple([tup_label(label("label"), string("a string value"))]),
        dhexp_of_uexp(
          tuple([tup_label(label("label"), string("a string value"))]),
        ),
      )
    );

  let singleton_labeled_tuple_elaborates_labels = () =>
    alco_check(
      "let x : (l=String) = \"a\" in x",
      Exp.(
        let_(
          Pat.(
            asc(var("x"), Typ.(prod([tup_label(label("l"), string())])))
          ),
          tuple([tup_label(label("l"), string("a"))]),
          var("x"),
        )
      ),
      dhexp_of_uexp(parse_exp("let x : (l=String) = \"a\" in x")),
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
          prod([
            tup_label(label("a"), Typ.int()),
            tup_label(label("b"), Typ.string()),
            float(),
            tup_label(label("c"), Typ.bool()),
          ]),
        )
      );
    let rearranged_labeled_tuple_program: Exp.t =
      Exp.(
        let_(
          Pat.(asc(var("val"), typ)),
          parens(
            tuple([
              int(1),
              float(1.0),
              tup_label(label("c"), bool(true)),
              tup_label(label("b"), string("a")),
            ]),
          ),
          var("val"),
        )
      );

    alco_check(
      "Labeled Tuple rearrangement",
      Exp.(
        let_(
          Pat.(asc(var("val"), typ)),
          tuple([
            tup_label(label("a"), int(1)),
            tup_label(label("b"), string("a")),
            float(1.0),
            tup_label(label("c"), bool(true)),
          ]),
          var("val"),
        )
      ),
      dhexp_of_uexp(rearranged_labeled_tuple_program),
    );
  };

  let does_not_crash = (~name: string, exps: QCheck.arbitrary(Exp.t)) =>
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name,
        ~count=1000,
        exps,
        exp => {
          let _ = dhexp_of_uexp(exp);
          true;
        },
      ),
    );

  /* Elaborates without raising. */
  let elaborates = (message: string, expression: string) =>
    test_case(message, `Quick, () =>
      ignore(dhexp_of_uexp(parse_exp(expression)))
    );
  let tests = [
    test_case("Single integer", `Quick, single_integer),
    test_case("Empty hole", `Quick, empty_hole),
    test_case("Free variable", `Quick, free_var),
    test_case("Let expression", `Quick, let_exp),
    test_case("Consistent if statement", `Quick, consistent_if),
    test_case("An unapplied function", `Quick, unapplied_function),
    test_case("Application of function on free variable", `Quick, ap_fun),
    test_case(
      "A traversal visits a module inside a filter",
      `Quick,
      () => {
        let visited = ref(0);
        let _ =
          Language.Exp.map_term(
            ~f_mod=
              (continue, m) => {
                visited := visited^ + 1;
                continue(m);
              },
            parse_exp("pause { let x = 1 } in 0"),
          );
        check(bool, "module items visited", true, visited^ > 0);
      },
    ),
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
        parse_exp({|4 : String|}),
        dhexp_of_uexp(parse_exp({|4 : String|})),
      )
    ),
    test_case("Inconsistent let ascription", `Quick, () =>
      alco_check(
        {|let x : String = 4  in x|},
        Exp.(
          let_(
            Pat.(asc(var("x"), Typ.string())),
            asc(int(4), Typ.string()),
            var("x"),
          )
        ),
        dhexp_of_uexp(parse_exp({|let x : String = 4 in x|})),
      )
    ),
    test_case("Inconsistent list ascription", `Quick, () =>
      alco_check(
        {|[1,2,3] : [String]|},
        parse_exp({|[1 : String, 2 : String, 3 : String] : [String]|}),
        dhexp_of_uexp(parse_exp({|[1,2,3] : [String]|})),
      )
    ),
    test_case("Inlines type aliases", `Quick, () =>
      alco_check(
        {|type T = [String] in [1,2,3] : T|},
        parse_exp({|[1 : String, 2 : String, 3 : String] : [String]|}),
        dhexp_of_uexp(parse_exp({|type T = [String] in [1,2,3] : T|})),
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
    test_case("Recursive singleton labeled tuples accept holes", `Quick, () => {
      List.iter(
        [
          "let m : rec T -> (x = T) = ? in 1",
          "type T = (x = T) in let m : T = ? in m",
          "let m : rec T -> (x = T) = (x = ?) in m",
        ],
        ~f=source =>
        check(
          bool,
          source,
          false,
          statics_info(source) |> List.exists(~f=Info.is_error),
        )
      )
    }),
    test_case(
      "Recursive singleton labeled tuples report type mismatches", `Quick, () => {
      List.iter(
        [
          "let m : rec T -> (x = T) = 1 in 1",
          "type T = (x = T) in let m : T = (x = 1) in m",
        ],
        ~f=source =>
        check(
          bool,
          source,
          true,
          statics_info(source)
          |> List.concat_map(~f=Info.marks_of)
          |> List.exists(
               ~f=
                 fun
                 | Mark.ExpectationMismatch(_) => true
                 | _ => false,
             ),
        )
      )
    }),
    test_case(
      "Implicit outer tuple wrapping survives an inner recursive cycle",
      `Quick,
      () =>
      switch (
        dhexp_of_uexp(parse_exp("let m : (a = rec T -> (x = T)) = ? in m.a")).
          term
      ) {
      | Let(_, def, _) =>
        alco_check(
          "the definition keeps its outer label around the hole",
          Exp.(tuple([tup_label(label("a"), empty_hole())])),
          def,
        )
      | _ => fail("expected an elaborated let")
      }
    ),
    test_case(
      "Only wrappers inside a multi-step recursive cycle are discarded",
      `Quick,
      () => {
        let cases =
          Exp.[
            ("let m : rec T -> (x = (y = T)) = ? in m", empty_hole()),
            (
              "let m : (a = (b = rec T -> (x = (y = T)))) = ? in m.a.b",
              tuple([
                tup_label(
                  label("a"),
                  tuple([tup_label(label("b"), empty_hole())]),
                ),
              ]),
            ),
          ];
        List.iter(cases, ~f=((source, expected)) =>
          switch (dhexp_of_uexp(parse_exp(source)).term) {
          | Let(_, def, _) => alco_check(source, expected, def)
          | _ => fail("expected an elaborated let: " ++ source)
          }
        );
      },
    ),
    test_case(
      "Singleton labeled tuple analysis adds label",
      `Quick,
      () => {
        let typ =
          Typ.(parens(prod([tup_label(label("l"), Typ.string())])));
        alco_check(
          "Singleton labeled tuple analysis adds label",
          Exp.(
            let_(
              Pat.(asc(var("x"), typ)),
              tuple([tup_label(label("l"), string("a"))]),
              var("x"),
            )
          ),
          dhexp_of_uexp(
            Exp.(
              let_(
                Pat.(asc(var("x"), typ)),
                parens(string("a")),
                var("x"),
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
              asc(var("x"), Typ.(prod([tup_label(label("a"), string())])))
            ),
            tuple([tup_label(label("a"), string("hello"))]),
            var("x"),
          )
        ),
        dhexp_of_uexp(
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
                var("zip_only"),
                Typ.(prod([tup_label(label("zip"), int())])),
              )
            ),
            tuple([tup_label(label("zip"), int(12345))]),
            var("zip_only"),
          )
        ),
        dhexp_of_uexp(
          parse_exp({|let zip_only : (zip=Int) = (zip=12345) in zip_only|}),
        ),
      )
    ),
    test_case("Livelit elaborates to expanded term", `Quick, () =>
      alco_check(
        "^slider(50)",
        Exp.int(50),
        dhexp_of_uexp(parse_exp("^slider(50)")),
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
            fn(
              Pat.(
                tuple([tup_label(label("a"), asc(var("x"), Typ.int()))])
              ),
              var("x"),
              Some(Typ.(prod([tup_label(label("a"), int())]))),
              None,
            ),
            tuple([tup_label(label("a"), int(1))]),
          )
        ),
        dhexp_of_uexp(parse_exp({|(fun a=(x:Int) -> x)(a=1)|})),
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
            fn(
              Pat.(
                tuple([tup_label(label("a"), asc(var("x"), Typ.int()))])
              ),
              var("x"),
              Some(Typ.(prod([tup_label(label("a"), Typ.int())]))),
              None,
            ),
            tuple([tup_label(label("a"), int(1))]),
          )
        ),
        dhexp_of_uexp(parse_exp({|(fun a=(x:Int) -> x)(1)|})),
      )
    ),
    test_case("nested different singleton labeled arguments", `Quick, () =>
      alco_check(
        {|let x : (b=c=String) = b="" in x|},
        Exp.(
          let_(
            Pat.(
              asc(
                var("x"),
                Typ.(
                  prod([
                    tup_label(
                      label("b"),
                      prod([tup_label(label("c"), string())]),
                    ),
                  ])
                ),
              )
            ),
            tuple([
              tup_label(
                label("b"),
                tuple([tup_label(label("c"), string(""))]),
              ),
            ]),
            var("x"),
          )
        ),
        dhexp_of_uexp(parse_exp({|let x : (b=c=String) = b="" in x|})),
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
            fn(
              Pat.(tuple([tup_label(label("a"), var("x"))])),
              var("x"),
              Some(
                Typ.(prod([tup_label(label("a"), unknown(Internal))])),
              ),
              None,
            ),
            tuple([tup_label(label("a"), int(1))]),
          )
        ),
        DHExp.strip_ascriptions(
          dhexp_of_uexp(parse_exp({|(fun a=x->x)(a=1)|})),
        ),
      )
    ),
    test_case("Singleton labeled argument let with unknown type", `Quick, () =>
      alco_check(
        {|let x : (a=?) = (a=1) in x|},
        Exp.(
          let_(
            Pat.var("x"),
            tuple([tup_label(label("a"), int(1))]),
            var("x"),
          )
        ),
        DHExp.strip_ascriptions(
          dhexp_of_uexp(parse_exp({|let x : (a=?) = (a=1) in x|})),
        ),
      )
    ),
    test_case(
      "Automatically add label in pattern inside type annotation", `Quick, () => {
      alco_check(
        "Adds label",
        dhexp_of_uexp(
          parse_exp(
            {|let fn : (a=String) -> Int =
  fun (a=a : String) -> 1
in 1|},
          ),
        ),
        dhexp_of_uexp(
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
        parse_exp({|(1, 2)|}),
        DHExp.strip_ascriptions(
          dhexp_of_uexp(parse_exp({|(1, 2) : (a= ,b= ,  )|})),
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
            Pat.var("x"),
            int(1),
            tuple([tup_label(label("x"), var("x"))]),
          )
        ),
        dhexp_of_uexp(parse_exp({|{ let x = 1 }|})),
      )
    ),
    test_case(
      "Module multiple bindings elaborates to labeled tuple", `Quick, () =>
      alco_check(
        {|{ let x = 1; let y = true }|},
        Exp.(
          let_(
            Pat.var("x"),
            int(1),
            let_(
              Pat.var("y"),
              bool(true),
              tuple([
                tup_label(label("x"), var("x")),
                tup_label(label("y"), var("y")),
              ]),
            ),
          )
        ),
        dhexp_of_uexp(parse_exp({|{ let x = 1; let y = true }|})),
      )
    ),
    test_case("Module in let binding preserves type", `Quick, () =>
      alco_check(
        {|let m = { let x = 1 } in m.x|},
        dhexp_of_uexp(parse_exp({|let m = (let x = 1 in (x=x)) in m.x|})),
        dhexp_of_uexp(parse_exp({|let m = { let x = 1 } in m.x|})),
      )
    ),
    test_case("Module with sig annotation elaborates labels", `Quick, () =>
      alco_check(
        {|let m : { let x : Int } = { let x = 1 } in m|},
        dhexp_of_uexp(
          parse_exp({|let m : (x=Int) = (let x = 1 in (x=x)) in m|}),
        ),
        dhexp_of_uexp(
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
        let elab = dhexp_of_uexp(uexp);
        Alcotest.check(
          Alcotest.list(id_typ),
          "ADT constructor/application ids preserved",
          adt_node_ids(body),
          adt_node_ids(elab),
        );
      },
    ),
    /* Normalization stops at its cap without raising, so a loop between
       aliases shows only in the type it leaves. */
    test_case(
      "A type alias of itself elaborates to a recursive type", `Quick, () =>
      alco_check(
        "(()) @< (rec x -> x) >",
        parse_exp("(()) @< (rec x -> x) >"),
        dhexp_of_uexp(parse_exp("type x = x in (()) @< x >")),
      )
    ),
    test_case("An alias of an alias of an unbound name", `Quick, () =>
      alco_check(
        "the first alias's y is unbound, so both are unknown",
        Exp.(typ_ap(parens(tuple([])), Typ.unknown(Hole(Invalid("y"))))),
        dhexp_of_uexp(parse_exp("type x = y in type y = x in (()) @< x >")),
      )
    ),
    elaborates(
      "A type applied in a pattern's ascription (#1625)",
      "let [(A: (Bool(Bool))), (_: (String))] = 0 in ()",
    ),
    elaborates(
      "A type application in a sum's argument (#1625)",
      "type x = + B((poly x -> ?)(?)) in case a | B => 0| B => 0 end",
    ),
    /* Both generators, as each has caught crashes the other missed: the full
       one has every form, and arb_exp makes much larger terms. */
    does_not_crash(
      ~name="Elaboration does not crash",
      QCheck_Util.arb_exp_full(),
    ),
    does_not_crash(
      ~name="Elaboration does not crash on larger terms",
      QCheck_Util.arb_exp(~minimal_idents=true, 50),
    ),
    /* No parser produces a bare ExplicitNonlabel pattern, so this builds one. */
    test_case(
      "A bare explicit nonlabel pattern elaborates to a wildcard",
      `Quick,
      () => {
        let pat = Pat.explicit_non_label();
        let uexp = Exp.(match(int(1), [(pat, int(2))]));
        let (info_map, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
        alco_check(
          "case 1 | _ => 2 end",
          Exp.(match(int(1), [(Pat.wild(), int(2))])),
          elab,
        );
        check(
          bool,
          "keeps its mark",
          true,
          switch (Statics.Map.lookup(Language.Pat.rep_id(pat), info_map)) {
          | Some(InfoPat({ marks: [Mark.ExplicitNonlabel], _ })) => true
          /* Any other info means the mark was lost. */
          | _ => false
          },
        );
      },
    ),
    /* `true` makes the pattern refutable: coverage, which must accept the
       `Label` type beside it, skips an irrefutable one. */
    elaborates(
      "A quoted label in a refutable let pattern elaborates",
      "let (`a`, true) = (x, x) in x",
    ),
    /* A binder typed by an alias of the function's whole type is the
       function's type, so the fixpoint's body needs no cast. The fixpoint is
       written: one that a recursive let elaborates to is never cast. */
    test_case(
      "A fixpoint typed by an alias of its body's type gets no body cast",
      `Quick,
      () => {
        let casts = ref(0);
        let fixpoints = ref(0);
        let _ =
          Language.Exp.map_term(
            ~f_exp=
              (continue, e: Language.Exp.t) => {
                switch (e.term) {
                | FixF(_, { term: Asc(_), _ }, _) =>
                  casts := casts^ + 1;
                  fixpoints := fixpoints^ + 1;
                | FixF(_) => fixpoints := fixpoints^ + 1
                /* only fixpoints are counted */
                | _ => ()
                };
                continue(e);
              },
            dhexp_of_uexp(
              parse_exp(
                "type F = Int -> Int in fix f : F -> fun n -> if n == 0 then 0 else f(n - 1)",
              ),
            ),
          );
        check(int, "fixpoint bodies with a cast", 0, casts^);
        check(int, "fixpoints in the elaboration", 1, fixpoints^);
      },
    ),
  ];
};
module MenhirElaborationTests = {
  //dhexp = expected
  //uexp = tested
  open IdTagged.FreshGrammar;

  let alco_check_menhir = (name: string, dhexp: string, uexp: Exp.t) =>
    alco_check(
      name,
      Grammar.map_exp_annotation(
        _ => IdTagged.IdTag.fresh(),
        MenhirParser.Conversion.Exp.of_menhir_ast(
          MenhirParser.Interface.parse_program(dhexp),
        ),
      ),
      dhexp_of_uexp(uexp),
    );

  //Test for an empty hole
  let empty_hole_str = "?";
  let empty_hole_uexp: Exp.t = Exp.empty_hole();
  let empty_hole_menhir = () =>
    alco_check_menhir("Empty hole (menhir)", empty_hole_str, empty_hole_uexp);

  //Test for a free variable
  let free_var_uexp: Exp.t = Exp.(parens(var("y")));
  let free_var_menhir = () =>
    alco_check_menhir(
      "Nonempty hole with free variable (menhir)",
      "y",
      dhexp_of_uexp(free_var_uexp),
    );

  //Menhir test for a binary operation
  let bin_op_uexp: Exp.t = Exp.(bin_op(Int(Plus), bool(false), var("y")));

  let bin_op_str = "(false : Int) + y";

  let bin_op_menhir = () =>
    alco_check_menhir(
      "Inconsistent binary integer operation (plus)",
      bin_op_str,
      dhexp_of_uexp(bin_op_uexp),
    );

  /* Inconsistent branches: elaboration puts each under an ascription to
     an unknown type. */
  let inconsistent_case_menhir_str = "
    case 4 == 3
    | true => (24 : ?)
    | false => (false : ?)
    end
";
  let inconsistent_case_uexp: Exp.t =
    Exp.(
      match(
        bin_op(Poly(Equals), int(4), int(3)),
        [(Pat.bool(true), int(24)), (Pat.bool(false), bool(false))],
      )
    );

  let inconsistent_case_menhir = () =>
    alco_check_menhir(
      "Inconsistent branches where the first branch is an integer and second branch is a boolean (menhir)",
      inconsistent_case_menhir_str,
      inconsistent_case_uexp,
    );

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
        Pat.(tuple([var("a"), var("b")])),
        tuple([int(4), int(6)]),
        bin_op(Int(Minus), var("a"), var("b")),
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
    Exp.(typ_ap(typ_fun(TPat.var("x"), int(4), None), Typ.int()));

  let typ_ap_menhir = () =>
    alco_check_menhir("Type ap test (menhir)", typ_ap_str, typ_ap_uexp);

  let constructor_str = "X/~";
  let constructor_uexp: Exp.t = Exp.constructor("X", None);
  let constructor_menhir = () =>
    alco_check_menhir(
      "Constructor test (menhir)",
      constructor_str,
      constructor_uexp,
    );

  /*
   <<1 / 2 ? `a`>>
       */
  let dynamic_error_hole_str = "<<(1/0) ? `DivideByZero`>>";
  let dynamic_error_hole_uexp: Exp.t =
    Exp.(
      dynamic_error_hole(
        bin_op(Int(Divide), int(1), int(0)),
        InvalidOperationError.DivideByZero,
      )
    );

  let dynamic_error_hole_menhir = () =>
    alco_check_menhir(
      "Dynamic error hole (menhir)",
      dynamic_error_hole_str,
      dynamic_error_hole_uexp,
    );

  /* `undefined` is the keyword (below); `undef` is a plain variable */
  let undef_str = "undef";
  let undef_uexp: Exp.t = Exp.var("undef");
  let undef_menhir = () =>
    alco_check_menhir("Undef is a variable (menhir)", undef_str, undef_uexp);

  let test_str = "test (1 : Bool) end";
  let test_uexp: Exp.t = Exp.(test(int(1)));
  let test_menhir = () =>
    alco_check_menhir("Test failed (menhir)", test_str, test_uexp);

  let filter_str = "eval 1 in 0";
  let stepper_filter_kind: TermBase.stepper_filter_kind_t =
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
undefined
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
    Exp.(ty_alias(TPat.var("x"), Typ.int(), Exp.var("x")));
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
  let fixf_uexp: Exp.t = Exp.(fix_f(Pat.var("x"), int(1), None));
  let fixf_menhir = () =>
    alco_check_menhir("FixF test (menhir)", fixf_str, fixf_uexp);

  let tests = [
    test_case("Filter test (menhir)", `Quick, filter_menhir),
    test_case("Test failed (menhir)", `Quick, test_menhir),
    test_case(
      "Dynamic error hole (menhir)",
      `Quick,
      dynamic_error_hole_menhir,
    ),
    test_case("Constructor test (menhir)", `Quick, constructor_menhir),
    test_case("Type ap test (menhir)", `Quick, typ_ap_menhir),
    test_case("Let expression for a tuple (menhir)", `Quick, let_exp_menhir),
    test_case("Single integer (menhir)", `Quick, single_integer_menhir),
    test_case("Empty hole (menhir)", `Quick, empty_hole_menhir),
    test_case("Free var (menhir)", `Quick, free_var_menhir),
    test_case("Bin op (menhir)", `Quick, bin_op_menhir),
    test_case("Inconsistent case (menhir)", `Quick, inconsistent_case_menhir),
    test_case("Consistent if (menhir)", `Quick, consistent_if_menhir),
    test_case("Undef is a variable (menhir)", `Quick, undef_menhir),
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

/* Elaborations the runtime can use as they are. */
module RuntimeSafeElaboration = {
  open Test_Evaluator_Prelude;
  module E = IdTagged.FreshGrammar.Exp;

  let statics_of = (e: Exp.t) =>
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);

  let check_marks = (expected: list(Mark.t), e: Exp.t, info_map) =>
    switch (Statics.Map.lookup_exp(Exp.rep_id(e), info_map)) {
    | Some({ marks, _ }) =>
      check(
        list(string),
        "marks",
        List.map(~f=Mark.show, expected),
        List.map(~f=Mark.show, marks),
      )
    | None => fail("no info for the expression")
    };

  /* Transition implements no BuiltinFun of this name, so it elaborates to
     Invalid, marked free, and applying it is indeterminate. No surface syntax
     reaches this, so the terms are built by hand. */
  let unimplemented_builtin = (~kind: string, name: string) =>
    test_case(
      "BuiltinFun of " ++ kind ++ " is Invalid",
      `Quick,
      () => {
        let builtin = E.builtin_fun(name);
        let expected = E.(ap(Forward, invalid(name), empty_hole()));
        let (info_map, elab) =
          statics_of(E.(ap(Forward, builtin, empty_hole())));
        check(dhexp_typ, "elaboration", expected, elab);
        check_marks([Free(name)], builtin, info_map);
        check(dhexp_typ, "result", expected, evaluate(elab));
      },
    );

  let implemented_builtin =
    test_case(
      "BuiltinFun of an OCaml builtin stays one",
      `Quick,
      () => {
        let builtin = E.builtin_fun("string_length");
        let ap = E.(ap(Forward, builtin, string("abc")));
        let (info_map, elab) = statics_of(ap);
        check(dhexp_typ, "elaboration", ap, elab);
        check_marks([], builtin, info_map);
        check(dhexp_typ, "result", E.int(3), evaluate(elab));
      },
    );

  /* Evaluation has no context to look a type alias up in, and TyAlias is
     erased, so no type in an elaboration names one. Checked again on its own,
     as each step is, the elaboration then has no error and elaborates to
     itself. The sources call their aliases T, F and S. */
  let aliases = ["T", "F", "S"];
  let names_no_alias = (~elaborates_to_itself=true, name: string, src: string) =>
    test_case(
      "No alias in the elaboration of " ++ name,
      `Quick,
      () => {
        let elab = elaborate(parse_exp(src));
        let named = ref([]);
        let _ =
          Exp.map_term(
            ~f_typ=
              (continue, t: Typ.t) => {
                switch (t.term) {
                | Var(v)
                    when
                      List.mem(
                        aliases,
                        TyVar.written(v),
                        ~equal=String.equal,
                      ) =>
                  named := [TyVar.written(v), ...named^]
                /* only a variable names an alias; continue visits the rest */
                | _ => ()
                };
                continue(t);
              },
            elab,
          );
        check(list(string), "aliases named", [], named^);
        let (info_map, again) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(None), elab);
        check(
          int,
          "errors when checked again",
          0,
          List.length(Statics.Map.error_ids(info_map)),
        );
        if (elaborates_to_itself) {
          check(dhexp_typ, "elaborated again", elab, again);
        };
      },
    );

  let alias_tests = [
    names_no_alias(
      "an annotated function",
      "type T = Int in fun (x : T) -> x",
    ),
    names_no_alias(
      "a function checked against an alias",
      "type T = Int in let f : T -> T = fun x -> x in f",
    ),
    names_no_alias(
      "a function checked against a parenthesized alias",
      "type T = Int in type F = ((T) -> T) in let f : (F) = fun x -> x in f",
    ),
    names_no_alias(
      "a function checked against a signature's alias",
      "type S = { let x : Int } in let f : S -> Int = fun m -> m.x in f",
    ),
    names_no_alias(
      "a function with a refutable parameter",
      "type T = + A(Int) in fun (A(n) : T) -> n",
    ),
    /* The binder's type is not written, so the fixpoint checked on its own
       takes it to be unknown and casts the body to that. */
    names_no_alias(
      ~elaborates_to_itself=false,
      "a recursive function",
      "type T = Int in let f = fun (x : T) -> (x, f) in f",
    ),
    names_no_alias(
      "a cons onto a tail of unknown type",
      "type T = Int in let l : ? = [1] in (2 : T) :: l",
    ),
    names_no_alias(
      "a list with an element of unknown type",
      "type T = Int in let v : ? = 1 in [(2 : T), v]",
    ),
    names_no_alias(
      "a list checked against an alias",
      "type T = + A(Int) + B in let v : ? = A(3) in let xs : [T] = [B, v] in xs",
    ),
    names_no_alias(
      "an if with a branch of unknown type",
      "type T = Int in let v : ? = 1 in if true then (2 : T) else v",
    ),
    names_no_alias(
      "a case with a branch of unknown type",
      "type T = Int in let v : ? = 1 in case 0 | 1 => (2 : T) | _ => v end",
    ),
    names_no_alias("a fixpoint", "type T = Int in fix x : T -> (1 : ?)"),
  ];

  /* A `_` outside an application's arguments is a hole, so no rewrite can
     move a placeholder into an argument slot. */
  let stray_deferral =
    test_case(
      "A stray deferral elaborates to a hole",
      `Quick,
      () => {
        let deferral = IdTagged.FreshGrammar.Exp.deferral(OutsideAp);
        let pair = e => IdTagged.FreshGrammar.Exp.(tuple([e, int(1)]));
        let (info_map, elab) = statics_of(pair(deferral));
        check(
          dhexp_typ,
          "elaboration",
          pair(IdTagged.FreshGrammar.Exp.empty_hole()),
          elab,
        );
        check_marks([IsDeferral(OutsideAp)], deferral, info_map);
      },
    );

  /* An expression where a label should be is an error, but it elaborates like
     any other. Counted, since dhexp_typ takes all holes to be equal, and such
     a label parses to a MultiHole. */
  let stray_deferral_in_label =
    test_case(
      "A stray deferral in a label elaborates to a hole",
      `Quick,
      () => {
        module E = IdTagged.FreshGrammar.Exp;
        let deferrals = (e: Exp.t): int => {
          let count = ref(0);
          let _ =
            Exp.map_term(
              ~f_exp=
                (continue, e) => {
                  if (Exp.is_deferral(e)) {
                    count := count^ + 1;
                  };
                  continue(e);
                },
              e,
            );
          count^;
        };
        let entry = E.(tup_label(deferral(OutsideAp), int(1)));
        check(int, "alone", 0, deferrals(elaborate(entry)));
        check(
          int,
          "in a tuple",
          0,
          deferrals(elaborate(E.(tuple([entry, int(2)])))),
        );
      },
    );

  /* Elaborating a malformed label must not turn it into a label: dropping
     these parentheses would, while statics still reports no label `a`. */
  let malformed_label_stays_malformed =
    test_case(
      "A malformed label does not elaborate to a label",
      `Quick,
      () => {
        module E = IdTagged.FreshGrammar.Exp;
        let entry = E.(tup_label(parens(label("a")), int(1)));
        check(
          bool,
          "alone",
          false,
          Option.is_some(Exp.match_tup_label(elaborate(entry))),
        );
        let projection =
          evaluate(
            elaborate(E.(dot(tuple([entry, int(2)]), label("a")))),
          );
        check(
          bool,
          "projected from a tuple",
          false,
          Equality.syntactic.exp(projection, E.int(1)),
        );
      },
    );

  /* The same after a dot, where statics marks the label as a bad one. */
  let malformed_dot_label_stays_malformed =
    test_case(
      "A malformed label after a dot does not project",
      `Quick,
      () => {
        module E = IdTagged.FreshGrammar.Exp;
        let entries = E.(tuple([tup_label(label("a"), int(1)), int(2)]));
        let projects = (lab: Exp.t): bool =>
          Equality.syntactic.exp(
            evaluate(elaborate(E.dot(entries, lab))),
            E.int(1),
          );
        check(bool, "a label", true, projects(E.label("a")));
        check(
          bool,
          "a label in parentheses",
          false,
          projects(E.(parens(label("a")))),
        );
        let projects_column = (lab: Exp.t): bool =>
          Equality.syntactic.exp(
            evaluate(elaborate(E.(dot(list_lit([entries]), lab)))),
            E.(list_lit([int(1)])),
          );
        check(
          bool,
          "a label, over a list",
          true,
          projects_column(E.label("a")),
        );
        check(
          bool,
          "a label in parentheses, over a list",
          false,
          projects_column(E.(parens(label("a")))),
        );
      },
    );

  /* The builtins that take labels have their own statics, for a partial
     application too; its arguments elaborate as they do anywhere else. */
  let partial_label_builtin =
    test_case(
      "The arguments of a partially applied label builtin are elaborated",
      `Quick,
      () => {
        let elab = src => elaborate(parse_exp(src));
        List.iter(
          ~f=
            ((stray, hole)) =>
              check(dhexp_typ, stray, elab(hole), elab(stray)),
          [
            ("omit_labels((a=_, b=2), _)", "omit_labels((a=?, b=2), _)"),
            ("group_by_label([(a=_)], _)", "group_by_label([(a=?)], _)"),
            ("to_lvs(_, (_, 1))", "to_lvs(_, (?, 1))"),
          ],
        );
        /* The ascription labels the pair, which the projection relies on. */
        let result = args =>
          evaluate(
            elab(
              "type T = (x=Int, y=Int) in omit_labels((a=((1, 2) : T).x, b=2), "
              ++ args,
            ),
          );
        check(dhexp_typ, "result", result("`b`)"), result("_)(`b`)"));
      },
    );

  /* The same for the builtins that take labels: statics marks the malformed
     label, and the builtin is stuck on it. */
  let malformed_builtin_label_stays_malformed =
      (~name: string, ~data: string, ~result: string) =>
    test_case(
      name ++ " does not use a malformed label",
      `Quick,
      () => {
        let bad_labels = (e: Exp.t): int => {
          let (info_map, _) = statics_of(e);
          let count = ref(0);
          let _ =
            Exp.map_term(
              ~f_exp=
                (continue, e) => {
                  switch (Statics.Map.lookup_exp(Exp.rep_id(e), info_map)) {
                  | Some({ marks, _ }) =>
                    let is_bad = Poly.equal(Mark.BadLabel(Exp(e)));
                    count := count^ + List.count(marks, ~f=is_bad);
                  | None => fail("no info for a subexpression")
                  };
                  continue(e);
                },
              e,
            );
          count^;
        };
        let full = lab => name ++ "(" ++ data ++ ", " ++ lab ++ ")";
        let partial = lab => name ++ "(_, " ++ lab ++ ")(" ++ data ++ ")";
        List.iter(
          ~f=
            ap => {
              let src = ap("`a`");
              let e = parse_exp(src);
              check(int, src ++ ": marks", 0, bad_labels(e));
              check(
                dhexp_typ,
                src,
                parse_exp(result),
                evaluate(elaborate(e)),
              );
              List.iter(
                ~f=
                  lab => {
                    let src = ap(lab);
                    let e = parse_exp(src);
                    check(int, src ++ ": marks", 1, bad_labels(e));
                    let is_stuck =
                      switch (evaluate(elaborate(e)).term) {
                      | Ap(_) => true
                      /* A stuck call is still a call. Any other term, whatever
                         its constructor, is something the builtin returned. */
                      | _ => false
                      };
                    check(bool, src ++ ": stuck", true, is_stuck);
                  },
                ["(`a`)", "((`a`))", "(`a` : ?)"],
              );
            },
          [full, partial],
        );
        /* A `_` in a label's place is still filled by a later argument. */
        let src = full("_") ++ "(`a`)";
        check(
          dhexp_typ,
          src,
          parse_exp(result),
          evaluate(elaborate(parse_exp(src))),
        );
      },
    );

  /* A step can leave a constructor pattern under a scrutinee of another type
     than it was elaborated with. The type it was given then still stands. */
  let constructor_pattern_keeps_its_type =
      (~name: string, pat_ty: option(string)) =>
    test_case(
      name,
      `Quick,
      () => {
        module E = IdTagged.FreshGrammar.Exp;
        module P = IdTagged.FreshGrammar.Pat;
        let typ = (src: string): Typ.t =>
          switch (elaborate(parse_exp("? : (" ++ src ++ ")")).term) {
          | Asc(_, t) => t
          /* the source is an ascription */
          | _ => fail("expected an ascription")
          };
        let elaborated =
          E.(
            match(
              asc(empty_hole(), typ("+ B + C")),
              [
                (
                  P.constructor("B", Some(Option.map(~f=typ, pat_ty))),
                  int(1),
                ),
                (P.wild(), int(2)),
              ],
            )
          );
        let (_, again) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(None), elaborated);
        check(dhexp_typ, "elaborated again", elaborated, again);
      },
    );

  let tests = [
    stray_deferral,
    stray_deferral_in_label,
    malformed_label_stays_malformed,
    malformed_dot_label_stays_malformed,
    partial_label_builtin,
    malformed_builtin_label_stays_malformed(
      ~name="project_labels",
      ~data={|(a="x", b=2)|},
      ~result={|(_="x")|},
    ),
    malformed_builtin_label_stays_malformed(
      ~name="select_labels",
      ~data={|(a="x", b=2)|},
      ~result={|(a="x")|},
    ),
    malformed_builtin_label_stays_malformed(
      ~name="omit_labels",
      ~data={|(a="x", b=2, c=3)|},
      ~result={|(b=2, c=3)|},
    ),
    malformed_builtin_label_stays_malformed(
      ~name="group_by_label",
      ~data={|[(a="x", b=2, c=3)]|},
      ~result={|(x=[(b=2, c=3)])|},
    ),
    implemented_builtin,
    unimplemented_builtin(~kind="an unknown name", "x"),
    unimplemented_builtin(~kind="a builtin written in Hazel", "length"),
    unimplemented_builtin(~kind="a constant", "pi"),
    constructor_pattern_keeps_its_type(
      ~name="A constructor pattern keeps its type when checked again",
      Some("+ B"),
    ),
    constructor_pattern_keeps_its_type(
      ~name="A free constructor pattern stays free when checked again",
      None,
    ),
    ...alias_tests,
  ];
};

let tests = [
  ("Elaboration tests", PlainTests.tests @ RuntimeSafeElaboration.tests),
  ("Menhir elaboration tests", MenhirElaborationTests.tests),
];
