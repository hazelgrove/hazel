open Alcotest;
open Language;

/*Create a testable type for dhexp which requires
  an equal function (dhexp_eq) and a print function (dhexp_print) */
let dhexp_typ = {
  // This is syntactic with ignore_wrappers=true
  let equal =
    Equality.(
      equality({
        ...syntactic_settings,
        /* A binder is named by its place, which an expected term has not. */
        type_alpha: true,
        ignore_parens: true,
        ignore_projectors: true,
        ignore_unknown_provenance: true,
        ignore_list_types: true,
      })
    ).
      exp;
  /* Expectations are written in plain names, and statics names each type
     binding by its site, so elaborations are compared as written. */
  testable(Fmt.using(Exp.show, Fmt.string), (a, b) =>
    equal(TyVar_Util.exp_as_written(a), TyVar_Util.exp_as_written(b))
  );
};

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
      List.iter(~f=entry => go(TupleEntry.value(entry)), es);
    | ListLit((es, _)) => List.iter(~f=go, es)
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
    | Cons(e1, e2, _)
    | TupleExtension(e1, e2) =>
      go(e1);
      go(e2);
    | Dot(e, _)
    | UnOp(_, e)
    | Parens(e)
    | Projector(_, e)
    | Asc(e, _)
    | Use(_, e)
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
      List.iter(~f=entry => go(TupleEntry.value(entry)), es);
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
          Pat.(asc(var("x"), Typ.int())),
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
          [string("hello"), int(1), deferral(InApNth(0))],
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
            [string("hello"), int(1), deferral(InApNth(0))],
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

  /* Only for its labels is a partial application cast to its type. */
  let deferral_with_label = () => {
    let f = "(fun (a=x : Int, b=y : Int) -> x)";
    alco_check(
      f ++ "(a=_, 1)",
      Exp.asc(
        Grammar.DeferredAp(
          dhexp_of_uexp(parse_exp(f)),
          [
            Exp.labeled("a", Exp.deferral(InApNth(0))),
            Exp.labeled("b", Exp.int(1)),
          ],
        )
        |> IdTagged.fresh,
        Typ.(arrow(prod_entries([labeled("a", int())]), int())),
      ),
      dhexp_of_uexp(parse_exp(f ++ "(a=_, 1)")),
    );
  };

  let ap_of_deferral_of_hole = () =>
    alco_check(
      "?(_, _, 3)(1., true)",
      Exp.(
        ap(
          Forward,
          deferred_ap(
            empty_hole(),
            [deferral(InApNth(0)), deferral(InApNth(1)), int(3)],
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
          prod_entries([
            labeled("street", string()),
            labeled("city", string()),
            labeled("state", string()),
            labeled("zipcode", int()),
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
          tuple_entries([
            labeled("street", string("123 Maple St")),
            labeled("city", string("Ann Arbor")),
            labeled("state", string("MI")),
            labeled("zipcode", int(48103)),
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
        tuple_entries([labeled("label", string("a string value"))]),
        dhexp_of_uexp(
          tuple_entries([labeled("label", string("a string value"))]),
        ),
      )
    );

  let singleton_labeled_tuple_elaborates_labels = () =>
    alco_check(
      "let x : (l=String) = \"a\" in x",
      Exp.(
        let_(
          Pat.(
            asc(var("x"), Typ.(prod_entries([labeled("l", string())])))
          ),
          tuple_entries([labeled("l", string("a"))]),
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
          prod_entries([
            labeled("a", Typ.int()),
            labeled("b", Typ.string()),
            Unlabeled(float()),
            labeled("c", Typ.bool()),
          ]),
        )
      );
    let rearranged_labeled_tuple_program: Exp.t =
      Exp.(
        let_(
          Pat.(asc(var("val"), typ)),
          parens(
            tuple_entries([
              Unlabeled(int(1)),
              Unlabeled(float(1.0)),
              labeled("c", bool(true)),
              labeled("b", string("a")),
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
          tuple_entries([
            labeled("a", int(1)),
            labeled("b", string("a")),
            Unlabeled(float(1.0)),
            labeled("c", bool(true)),
          ]),
          var("val"),
        )
      ),
      dhexp_of_uexp(rearranged_labeled_tuple_program),
    );
  };

  let does_not_crash = (~name, ~count, ~parts=?, exps) =>
    QuickAndSlow.law(
      ~count,
      ~parts?,
      name,
      exps,
      exp => {
        let _ = dhexp_of_uexp(exp);
        true;
      },
    );

  /* Elaborates without raising. */
  let elaborates = (message: string, expression: string) =>
    test_case(message, `Quick, () =>
      ignore(dhexp_of_uexp(parse_exp(expression)))
    );
  let examples = [
    test_case(
      "Let alignment preserves written unknown labels",
      `Quick,
      () => {
        let program = parse_exp("let (a=x, b=y) = (?=1, b=2) in x");
        alco_check(
          "unknown label survives elaboration",
          program,
          dhexp_of_uexp(program),
        );
      },
    ),
    test_case(
      "Elaboration keeps an explicit _",
      `Quick,
      () => {
        let explicit_nonlabels = src => {
          let count = ref(0);
          let _: Language.Exp.t =
            Language.Exp.map_term(
              ~f_label=
                (continue, l) => {
                  switch (Language.Label.status(l)) {
                  | NoLabel => count := count^ + 1
                  | Named(_)
                  | UnknownLabel => ()
                  };
                  continue(l);
                },
              dhexp_of_uexp(parse_exp(src)),
            );
          count^;
        };
        List.iter(
          [
            ("(_=1, 2)", 1),
            ("let (_=x, y) = (1, 2) in x", 1),
            ("let f = fun (x : Int, y : Int) -> x in f(_=1, _)", 1),
          ],
          ~f=((src, expected)) =>
          check(int, src, expected, explicit_nonlabels(src))
        );
      },
    ),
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
      "Function application with a deferred argument that has a label",
      `Quick,
      deferral_with_label,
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
    test_case(
      "A fixpoint's body of its binder's type gets no cast", `Quick, () =>
      alco_check(
        "fix (f : Int -> Int) -> fun n -> f(n)",
        Exp.(
          fix_f(
            Pat.(asc(var("f"), Typ.(arrow(int(), int())))),
            fn(
              Pat.(asc(var("n"), Typ.int())),
              ap(Forward, var("f"), var("n")),
              Some(Typ.int()),
              None,
            ),
            None,
          )
        ),
        dhexp_of_uexp(parse_exp("fix (f : Int -> Int) -> fun n -> f(n)")),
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
    /* A `_` that no application's argument is has no later argument to stand
       for. */
    test_case(
      "A stray _ elaborates to a hole, also in a malformed label",
      `Quick,
      () => {
        let deferrals = (e: Exp.t): int => {
          let count = ref(0);
          let _: Exp.t =
            Language.Exp.map_term(
              ~f_exp=
                (continue, e) => {
                  if (Language.Exp.is_deferral(e)) {
                    count := count^ + 1;
                  };
                  continue(e);
                },
              e,
            );
          count^;
        };
        List.iter(
          [
            ("(_, 1)", 0),
            ("((_)=1, 2)", 0),
            ("((_)=1)", 0),
            ("(a=1).(_)", 0),
            ("omit_labels((a=_, b=2), _)", 1),
            ("(fun (a=x, y) -> y)((_)=1, _)", 1),
          ],
          ~f=((source, expected)) =>
          check(
            int,
            source,
            expected,
            deferrals(dhexp_of_uexp(parse_exp(source))),
          )
        );
      },
    ),
    test_case(
      "Recursive definitions at a type that repeats a label",
      `Quick,
      () => {
        let source = "let (f, g) : (y=Int -> Int, y=Int -> Int) = (fun n -> g(n), fun n -> f(n)) in f";
        switch (dhexp_of_uexp(parse_exp(source)).term) {
        | Let(_, { term: FixF(_), _ }, _) => ()
        /* a recursive let elaborates to this: any other term is a failure */
        | _ => fail("expected a let of a fixpoint: " ++ source)
        };
      },
    ),
    /* A hole may be filled with anything, also with the labeled tuple. */
    test_case(
      "A hole where a labeled tuple is expected gets no label", `Quick, () =>
      List.iter(
        [
          "let m : (a = Int) = ? in m",
          "let m : (a = rec T -> (x = T)) = ? in m.a",
          "let m : rec T -> (x = (y = T)) = ? in m",
          "let m : (a = (b = rec T -> (x = (y = T)))) = ? in m.a.b",
        ],
        ~f=source =>
        switch (dhexp_of_uexp(parse_exp(source)).term) {
        | Let(_, def, _) =>
          alco_check(source, Exp.empty_hole(), DHExp.strip_ascriptions(def))
        /* a let elaborates to a let: any other term is a failure */
        | _ => fail("expected an elaborated let: " ++ source)
        }
      )
    ),
    test_case(
      "A value is lifted into a recursive type, not into nothing but labels",
      `Quick,
      () => {
        let cases =
          Exp.[
            (
              "let m : (a = rec T -> (x = [T])) = [] in m.a",
              tuple_entries([
                labeled(
                  "a",
                  tuple_entries([
                    labeled("x", list_lit(~ty=Language.Typ.unsettled, [])),
                  ]),
                ),
              ]),
            ),
            ("let m : (a = rec T -> (x = T)) = 1 in m.a", int(1)),
            ("let m : rec T -> (x = (y = T)) = 1 in m", int(1)),
            (
              "let m : (a = (b = rec T -> (x = (y = T)))) = 1 in m.a.b",
              int(1),
            ),
          ];
        List.iter(cases, ~f=((source, expected)) =>
          switch (dhexp_of_uexp(parse_exp(source)).term) {
          | Let(_, def, _) =>
            alco_check(source, expected, DHExp.strip_ascriptions(def))
          /* as above */
          | _ => fail("expected an elaborated let: " ++ source)
          }
        );
      },
    ),
    test_case(
      "Singleton labeled tuple analysis adds label",
      `Quick,
      () => {
        let typ = Typ.(parens(prod_entries([labeled("l", Typ.string())])));
        alco_check(
          "Singleton labeled tuple analysis adds label",
          Exp.(
            let_(
              Pat.(asc(var("x"), typ)),
              tuple_entries([labeled("l", string("a"))]),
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
              asc(var("x"), Typ.(prod_entries([labeled("a", string())])))
            ),
            tuple_entries([labeled("a", string("hello"))]),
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
                Typ.(prod_entries([labeled("zip", int())])),
              )
            ),
            tuple_entries([labeled("zip", int(12345))]),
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
                tuple_entries([labeled("a", asc(var("x"), Typ.int()))])
              ),
              var("x"),
              Some(Typ.(prod_entries([labeled("a", int())]))),
              None,
            ),
            tuple_entries([labeled("a", int(1))]),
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
                tuple_entries([labeled("a", asc(var("x"), Typ.int()))])
              ),
              var("x"),
              Some(Typ.(prod_entries([labeled("a", Typ.int())]))),
              None,
            ),
            tuple_entries([labeled("a", int(1))]),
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
                  prod_entries([
                    labeled("b", prod_entries([labeled("c", string())])),
                  ])
                ),
              )
            ),
            tuple_entries([
              labeled("b", tuple_entries([labeled("c", string(""))])),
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
              Pat.(tuple_entries([labeled("a", var("x"))])),
              var("x"),
              Some(Typ.(prod_entries([labeled("a", unknown(Internal))]))),
              None,
            ),
            tuple_entries([labeled("a", int(1))]),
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
            tuple_entries([labeled("a", int(1))]),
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
    /* A hole is still fillable by anything, the label included, so it is
       left alone until something fills it. */
    test_case("Does not add a label to a hole", `Quick, () =>
      alco_check(
        "Hole keeps no label",
        Exp.empty_hole(),
        DHExp.strip_ascriptions(dhexp_of_uexp(parse_exp({|? : (a=Int)|}))),
      )
    ),
    /* The record takes the value's id, so the value needs another, also
       under the ascription that a type error puts around it. */
    test_case("A lifted value doesn't share the record's id", `Quick, () =>
      List.iter(
        [
          {|let x : (a=Int) = 1 in x|},
          {|let x : (a=Int) = "s" in x|},
          {|let x : (a=(b=Int)) = "s" in x|},
          {|let x : (a=Int) = if true then "s" else "t" in x|},
        ],
        ~f=source => {
          let ids = ref([]);
          let _: Language.Exp.t =
            TermBase.Exp.map_term(
              ~f_exp=
                (continue, e: Language.Exp.t) => {
                  ids := [IdTagged.rep_id(e), ...ids^];
                  continue(e);
                },
              dhexp_of_uexp(parse_exp(source)),
            );
          check(
            bool,
            source,
            false,
            List.contains_dup(ids^, ~compare=Id.compare),
          );
        },
      )
    ),
    test_case("Adds a label to a wide tuple", `Quick, () =>
      alco_check(
        "Wide tuple becomes the labeled field",
        Exp.(
          tuple_entries([labeled("a", parens(tuple([int(1), int(2)])))])
        ),
        DHExp.strip_ascriptions(
          dhexp_of_uexp(parse_exp({|(1, 2) : (a=(Int, Int))|})),
        ),
      )
    ),
    /* ===== MODULE ELABORATION TESTS =====
       Modules elaborate to modules: each item keeps its elaborated
       definition, and the signature annotation
       stays a signature type. */
    test_case("Module single binding elaborates to a module", `Quick, () =>
      alco_check(
        {|{ let x = 1 }|},
        Exp.(module_([Mod.mod_let(Pat.var("x"), int(1))])),
        dhexp_of_uexp(parse_exp({|{ let x = 1 }|})),
      )
    ),
    test_case("Module multiple bindings elaborates to a module", `Quick, () =>
      alco_check(
        {|{ let x = 1; let y = true }|},
        Exp.(
          module_([
            Mod.mod_let(Pat.var("x"), int(1)),
            Mod.mod_let(Pat.var("y"), bool(true)),
          ])
        ),
        dhexp_of_uexp(parse_exp({|{ let x = 1; let y = true }|})),
      )
    ),
    test_case("Module type items are retained by elaboration", `Quick, () =>
      alco_check(
        {|{ type T = Int; let x = 1 }|},
        Exp.(
          module_([
            Mod.mod_type(TPat.var("T"), Typ.int()),
            Mod.mod_let(Pat.var("x"), int(1)),
          ])
        ),
        dhexp_of_uexp(parse_exp({|{ type T = Int; let x = 1 }|})),
      )
    ),
    /* Built by hand: the parser does not put a pattern or a type inside a
       hole. */
    test_case("A hole item keeps only its expression children", `Quick, () =>
      alco_check(
        "a hole item with a pattern child",
        Exp.(
          module_([Mod.mod_let(Pat.var("x"), int(1)), Mod.empty_hole()])
        ),
        dhexp_of_uexp(
          Exp.(
            module_([
              Mod.mod_let(Pat.var("x"), int(1)),
              Mod.multi_hole([Grammar.Pat(Pat.var("y"))]),
            ])
          ),
        ),
      )
    ),
    test_case("A hole pattern keeps only its pattern children", `Quick, () =>
      Alcotest.(check(bool))(
        "a hole pattern with a type child is an empty hole",
        true,
        switch (
          dhexp_of_uexp(
            Exp.(
              let_(
                Pat.multi_hole([Grammar.Typ(Typ.int())]),
                int(2),
                int(1),
              )
            ),
          ).
            term
        ) {
        | Let({ term: EmptyHole, _ }, _, _) => true
        | _ => false
        },
      )
    ),
    test_case("Module in let binding elaborates in place", `Quick, () =>
      alco_check(
        {|let m = { let x = 1 } in m.x|},
        Exp.(
          let_(
            Pat.var("m"),
            module_([Mod.mod_let(Pat.var("x"), int(1))]),
            dot(var("m"), Language.IdTagged.FreshGrammar.Label.label("x")),
          )
        ),
        dhexp_of_uexp(parse_exp({|let m = { let x = 1 } in m.x|})),
      )
    ),
    test_case("Module with sig annotation keeps the signature", `Quick, () =>
      alco_check(
        {|let m : { let x : Int } = { let x = 1 } in m|},
        Exp.(
          let_(
            Pat.asc(
              Pat.var("m"),
              Language.Typ.temp(
                Sig(
                  Closed(
                    Language.ClosedSig.of_items([
                      Sig.sig_let(Pat.asc(Pat.var("x"), Typ.int())),
                    ]),
                  ),
                ),
              ),
            ),
            module_([Mod.mod_let(Pat.var("x"), int(1))]),
            var("m"),
          )
        ),
        dhexp_of_uexp(
          parse_exp({|let m : { let x : Int } = { let x = 1 } in m|}),
        ),
      )
    ),
    test_case(
      "A module binding keeps its signature, also where its body is of another type (2955/F24)",
      `Quick,
      () => {
        /* The body, `true`, is checked against the outer `B.T`, Int, also where
           `B` is the inner module, whose `T` is Bool: the error is there, and
           the binding needs no ascription of its own. */
        let elab =
          dhexp_of_uexp(
            parse_exp(
              {|module B = { type T = Int } in let f = fun (x : B.T) -> x in f(module B : { type T = Bool; let a : Int; let b : Int } = { type T = Bool; let a = 1; let b = 2 } in true)|},
            ),
          );
        let bindings = ref([]);
        let _ =
          Language.Exp.map_term(
            ~f_exp=
              (continue, e) => {
                switch (e.term) {
                | Let({ term: Var("B"), _ }, _, _) =>
                  bindings := ["B", ...bindings^]
                | Let({ term: Asc(_), _ }, _, _) =>
                  bindings := ["annotated", ...bindings^]
                | Asc({ term: Let(_), _ }, _) =>
                  bindings := ["ascribed", ...bindings^]
                /* only bindings are collected; map_term visits every node */
                | _ => ()
                };
                continue(e);
              },
            elab,
          );
        Alcotest.(check(list(string)))(
          "bindings, outermost first",
          ["B", "annotated"],
          List.rev(bindings^),
        );
      },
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
    test_case("A re-export without an outer definition is unknown", `Quick, () =>
      alco_check(
        "(()) @< ? >",
        Exp.(typ_ap(parens(tuple([])), Typ.unknown(Internal))),
        dhexp_of_uexp(parse_exp("type x = x in (()) @< x >")),
      )
    ),
    test_case(
      "A literal re-export elaborates to the previous type", `Quick, () =>
      alco_check(
        "(()) @< Int >",
        parse_exp("(()) @< Int >"),
        dhexp_of_uexp(
          parse_exp("type x = Int in type x = x in (()) @< x >"),
        ),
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
    /* `true` makes the pattern refutable: coverage, which must accept the
       `Label` type beside it, skips an irrefutable one. */
    elaborates(
      "A quoted label in a refutable let pattern elaborates",
      "let (`a`, true) = (x, x) in x",
    ),
  ];

  /* Both generators: the full one has every form, and arb_exp makes much
     larger terms, with labels that meet the variables and one another. */
  let tests =
    examples
    @ does_not_crash(
        ~name="Elaboration does not crash",
        ~count=10000,
        QCheck_Util.arb_exp(~minimal_idents=true, 50),
      )
    @ does_not_crash(
        ~name="Elaboration does not crash on any form",
        ~count=1000,
        /* Building this generator takes longer than drawing the cases. */
        ~parts=1,
        QCheck_Util.arb_exp_full(),
      );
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
          Haz3lcore.FastParse.parse_program(dhexp),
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
  let list_exp_uexp: Exp.t =
    Exp.(list_lit(~ty=Language.Typ.unsettled, [int(1), int(2), int(3)]));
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
        ~ty=Language.Typ.unsettled,
        list_lit(~ty=Language.Typ.unsettled, [int(1), int(2)]),
        list_lit(~ty=Language.Typ.unsettled, [int(3), int(4)]),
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

/* The types that elaboration embeds in a term (StaticsBase.embedded_typ). */
module EmbeddedTypes = {
  /* `ty` once for each object in it that is a sum with the constructor. */
  let sums_with = (ctr, exp: Exp.t): list(Typ.t) => {
    let found = ref([]);
    let f_typ = (continue, ty: Typ.t) => {
      switch (Language.Typ.written_term(ty)) {
      | Sum(variants)
          when
            List.exists(
              variants,
              ~f=
                fun
                | ConstructorMap.Variant(c, _, _) => String.equal(c, ctr)
                | BadEntry(_) => false,
            ) =>
        found := [ty, ...found^]
      /* Any other type is not a sum with that constructor. */
      | _ => ()
      };
      continue(ty);
    };
    ignore(TermBase.Exp.map_term(~f_typ, exp): Exp.t);
    found^;
  };
  let objects = (tys: list(Typ.t)): int =>
    List.fold(tys, ~init=[], ~f=(seen, ty) =>
      List.exists(seen, ~f=phys_equal(ty)) ? seen : [ty, ...seen]
    )
    |> List.length;

  let one_object = () => {
    let (_, elab) =
      Test_Evaluator_Prelude.parse_exp(
        "type U = + P(Int) + Q in type T = + A(U) + B(Int) in
         let f : ? -> ? = fun x -> x in
         let x : [T] = [f(1), f(2), f(3)] in
         let y : [[T]] = [[f(4)], [B(5)], [A(P(6))]] in
         let z : U = f(7) in (x, y, z)",
      )
      |> StandaloneProgram.statics_and_elab;
    List.iter(
      ["A", "P"],
      ~f=ctr => {
        let sums = sums_with(ctr, elab);
        check(
          bool,
          ctr ++ ": held many times",
          true,
          List.length(sums) > 10,
        );
        /* One with the ids of the program, and one with temporary ids. */
        check(int, ctr ++ ": objects", 2, objects(sums));
      },
    );
  };

  let typ = testable(Fmt.using(Typ.show, Fmt.string), Typ.equal);
  let var = x => Typ.fresh(Var(TyVar.of_written(x)));
  let alias = (x, ty, ctx) =>
    Ctx.extend_alias(ctx, TyVar.of_written(x), Id.mk(), ty);

  let by_scope = () => {
    let ty = Typ.fresh(List(var("X")));
    let int_ctx = Ctx.empty |> alias("X", Typ.fresh(Atom(Int)));
    let bool_ctx = Ctx.empty |> alias("X", Typ.fresh(Atom(Bool)));
    let list = cls => Typ.fresh(List(Typ.fresh(Atom(cls))));
    let in_int = StaticsBase.embedded_typ(int_ctx, ty);
    check(typ, "X = Int", list(Int), in_int);
    check(
      typ,
      "X = Bool",
      list(Bool),
      StaticsBase.embedded_typ(bool_ctx, ty),
    );
    let with_var =
      Ctx.extend(
        int_ctx,
        VarEntry({
          name: TyVar.of_written("x"),
          id: Id.mk(),
          typ: ty,
          custom_statics: None,
          known: Known.nothing,
        }),
      );
    check(
      bool,
      "one object where a variable is bound since",
      true,
      phys_equal(in_int, StaticsBase.embedded_typ(with_var, ty)),
    );
  };

  let by_path = () => {
    let bind = (ctx, name, typ) =>
      Ctx.extend(
        ctx,
        VarEntry({
          name: TyVar.of_written(name),
          id: Id.mk(),
          typ,
          custom_statics: None,
          known: Known.nothing,
        }),
      );
    let m = (ty: Typ.t) =>
      Typ.fresh(
        Sig(
          Closed(ClosedSig.of_items([Sig.type_item(~id=Id.mk(), "T", ty)])),
        ),
      );
    let int = Typ.fresh(Atom(Int));
    let bool_ty = Typ.fresh(Atom(Bool));
    let first = bind(Ctx.empty, "m", m(int));
    let path = Typ.project(var("m"), ["T"]);
    let given = StaticsBase.embedded_typ(first, path);
    check(typ, "first module", int, given);
    check(
      bool,
      "unrelated value",
      true,
      phys_equal(
        given,
        StaticsBase.embedded_typ(bind(first, "x", int), path),
      ),
    );
    let shadows = bind(first, "m", int);
    check(
      typ,
      "non-module hides m",
      Typ.normalize(shadows, path),
      StaticsBase.embedded_typ(shadows, path),
    );
    check(
      typ,
      "replacement module",
      bool_ty,
      StaticsBase.embedded_typ(bind(shadows, "m", m(bool_ty)), path),
    );
    check(
      bool,
      "back in first module",
      true,
      phys_equal(given, StaticsBase.embedded_typ(first, path)),
    );
    let hidden = Sig.item_of_member(TypeAbstract("T", []));
    let abstract =
      bind(
        first,
        "m",
        Typ.fresh(Sig(Closed(ClosedSig.of_items([hidden])))),
      );
    let list = Typ.fresh(List(path));
    let erased = StaticsBase.embedded_typ(abstract, list);
    check(
      typ,
      "the hidden selection is erased",
      Typ.fresh(List(Typ.fresh(Unknown(Erased(path))))),
      erased,
    );
    check(
      typ,
      "checking the elaboration again with its owner recovers the selection",
      list,
      Typ.resolve_vars(abstract, erased),
    );
    check(
      typ,
      "a visible declaration of the same name cannot open the erased type",
      erased,
      Typ.resolve_vars(first, erased),
    );
    check(
      bool,
      "the erased type is shared too",
      true,
      phys_equal(
        erased,
        StaticsBase.embedded_typ(bind(abstract, "x", int), list),
      ),
    );
    check(
      typ,
      "a visible use of the same path",
      Typ.fresh(List(int)),
      StaticsBase.embedded_typ(first, list),
    );
  };
  /* `L` mentions `a`, which has no meaning outside of the binder. */
  let under_binder = () => {
    let ctx = Ctx.empty |> alias("L", Typ.fresh(List(var("a"))));
    let ty =
      Typ.fresh(
        Prod([
          Unlabeled(var("L")),
          Unlabeled(
            Typ.fresh(
              Poly(TPat.fresh(Var(TyVar.of_written("a"))), var("L")),
            ),
          ),
        ]),
      );
    check(
      typ,
      "as normalize finds it",
      Typ.normalize(ctx, ty),
      StaticsBase.embedded_typ(ctx, ty),
    );
  };

  /* What is known of a type is not dropped for how many scopes come after. */
  let many_scopes = () => {
    let ctx = Ctx.empty |> alias("X", Typ.fresh(Atom(Int)));
    let ty = Typ.fresh(List(var("X")));
    let before = StaticsBase.embedded_typ(ctx, ty);
    let _: Ctx.t =
      List.fold(
        List.init(200, ~f=i => "S" ++ Int.to_string(i)),
        ~init=ctx,
        ~f=(ctx, x) => {
          let ctx = ctx |> alias(x, Typ.fresh(Atom(Int)));
          let _: Typ.t = StaticsBase.embedded_typ(ctx, ty);
          ctx;
        },
      );
    check(
      bool,
      "one object after types in many scopes",
      true,
      phys_equal(before, StaticsBase.embedded_typ(ctx, ty)),
    );
  };

  /* However deep a name stands, it has the one normal form. */
  let deep_inside = () => {
    let ctx =
      Ctx.empty
      |> alias("B", Typ.fresh(Atom(Int)))
      |> alias("A", Typ.fresh(List(var("B"))));
    let nested =
      Fn.apply_n_times(~n=1000, ty => Typ.fresh(List(ty)), var("A"));
    let _: Typ.t = StaticsBase.embedded_typ(ctx, nested);
    check(
      typ,
      "found first in a thousand lists",
      Typ.fresh(List(Typ.fresh(Atom(Int)))),
      StaticsBase.embedded_typ(ctx, var("A")),
    );
  };

  let tests = [
    test_case("Equal types are one object", `Quick, one_object),
    test_case("Types in many scopes", `Quick, many_scopes),
    test_case("A name deep inside a type", `Quick, deep_inside),
    test_case("A type is resolved in its own scope", `Quick, by_scope),
    test_case("A name in and out of a binder", `Quick, under_binder),
    test_case("Normal forms follow the root of a path", `Quick, by_path),
  ];
};

/* Elaborations the runtime can use as they are. */
module RuntimeSafeElaboration = {
  /* This file's dhexp_typ, which the next line hides: it also compares the
     types stored on functions, which elaboration is to give again. */
  let elaboration = dhexp_typ;
  open Test_Evaluator_Prelude;
  module E = IdTagged.FreshGrammar.Exp;

  /* The type names in `elab` that nothing in it binds, in every type an
     expression holds: written on it, stored on a function, or carried by a
     constructor, which map_term passes over. Typ.free_vars leaves out names in
     holes, where the original text could not be read as a type. */
  let unresolved_type_names = (elab: Exp.t): list(string) => {
    let unresolved = ref([]);
    let note = (~bound, ty: Typ.t) => {
      unresolved := Typ.free_vars(~bound, ty) @ unresolved^;
      ty;
    };
    let rec visit = (~bound, e: Exp.t): Exp.t =>
      Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (e.term) {
            | TypFun(tp, body, _) =>
              let bound = TPat.tyvars_of(tp) @ bound;
              let _ = visit(~bound, body);
              e;
            | Constructor(_, Some(Some(ty))) =>
              let _ = note(~bound, ty);
              e;
            /* map_term finds the types in every other expression, and none
               binds a type name in an elaboration, where TyAlias is erased */
            | _ => continue(e)
            },
        ~f_pat=
          (continue, p) =>
            switch (p.term) {
            | Constructor(_, Some(Some(ty))) =>
              let _ = note(~bound, ty);
              p;
            /* map_term finds the types in every other pattern */
            | _ => continue(p)
            },
        ~f_typ=(_, ty) => note(~bound, ty),
        e,
      );
    let _ = visit(~bound=[], elab);
    List.map(unresolved^, ~f=TyVar.written);
  };

  /* Evaluation has no context to look a type alias up in, and TyAlias is
     erased, so no type in an elaboration names one. Checked again on its own,
     as each step is, the elaboration then has no error and elaborates to
     itself. */
  let names_no_alias = (~elaborates_to_itself=true, name: string, src: string) =>
    test_case(
      "No alias in the elaboration of " ++ name,
      `Quick,
      () => {
        let elab = elaborate(parse_exp(src));
        check(list(string), "names", [], unresolved_type_names(elab));
        let (info_map, again) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(None), elab);
        check(
          int,
          "errors when checked again",
          0,
          List.length(Statics.Map.error_ids(info_map)),
        );
        if (elaborates_to_itself) {
          check(elaboration, "elaborated again", elab, again);
        };
      },
    );

  /* Every type in an elaboration is closed under the binders around it. */
  let elaboration_has_no_unresolved_type_names = elab =>
    switch (unresolved_type_names(elab)) {
    | [] => ()
    | names =>
      QCheck.Test.fail_reportf(
        "[elaboration_has_no_unresolved_type_names] unresolved names {%s} in:\n%s",
        String.concat(~sep=", ", names),
        QCheck_Util.show_core_exp(elab),
      )
    };

  let statics_of = (e: Exp.t) =>
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);

  /* In the empty runtime context the unknown branch's cast must mean the
     type of the conditional, even when a functor guard surrounds its operand. */
  let branch_cast_has_result_type = (info, branch, operand, elab) => {
    let cast =
      Exp.find_subterm(elab, ~f=e => IdTagged.is_elab_ascription(e, operand));
    switch (cast) {
    | Some({ term: Asc(_, ty), _ }) =>
      let expected = elaborated_type(info, branch);
      if (!Typ.equal_up_to_aliases(Ctx.empty, expected, ty)) {
        QCheck.Test.fail_reportf(
          "[branch_cast_has_result_type] expected %s, got %s",
          QCheck_Util.show_core_typ(expected),
          QCheck_Util.show_core_typ(ty),
        );
      };
    | _ =>
      QCheck.Test.fail_report("[branch_cast_has_result_type] missing cast")
    };
  };

  /* Replace names throughout the drawn term and also use one in a branch
     opposite an unknown value. Even a draw with no type in it needs a cast. */
  let no_alias_in_any_elaboration = {
    module T = IdTagged.FreshGrammar.Typ;
    module TP = IdTagged.FreshGrammar.TPat;
    module P = IdTagged.FreshGrammar.Pat;
    module M = IdTagged.FreshGrammar.Mod;
    module MP = IdTagged.FreshGrammar.MPat;
    let alias_path = t => Test_Statics_Prelude.parse_typ("AliasMod." ++ t);
    let option_of = ty => T.typ_param_ap(T.var("Option"), ty);
    let either = () =>
      T.typ_param_ap(
        T.var("Either"),
        T.typ_tuple([T.var("Number"), T.var("Choice")]),
      );
    let signature = () =>
      Test_Statics_Prelude.parse_typ(
        "{ type U; let x : U; let opt : Option(U); let j : JSON }",
      );
    let functor_type = () => T.arrow(signature(), signature());
    let named = (variant, ty: Typ.t, continue) =>
      switch (variant, Language.Typ.written_term(ty)) {
      | (`Builtin, Atom(Int)) => T.var("Ord")
      | (`Recursive, Atom(Int)) => T.var("Rec")
      | (`Module, Atom(Int)) => alias_path("T")
      | (`Abstract, Atom(Int)) => signature()
      | (`Functor, Atom(Int)) => functor_type()
      | (`User, Atom(Int)) => T.var("Number")
      | (`Builtin, Atom(Bool)) => option_of(T.var("Number"))
      | (`Module, Atom(Bool)) => alias_path("Opt")
      /* All remaining families share Choice and Either for these atoms. */
      | (_, Atom(Bool)) => T.var("Choice")
      | (`Builtin, Atom(String)) => T.var("JSON")
      | (`Module, Atom(String)) => alias_path("J")
      /* Either combines the two local names in each remaining family. */
      | (_, Atom(String)) => either()
      /* Other forms can contain these atoms at any depth. */
      | _ => continue(ty)
      };
    let with_aliases = (variant, e: Exp.t) => {
      let ctr_name =
        switch (variant) {
        | `Builtin => "Some"
        | `Recursive => "RecNil"
        | `Module
        | `User
        | `Abstract
        | `Functor => "Yes"
        };
      Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (e.term) {
            | Constructor(_) => E.constructor(ctr_name, None)
            /* Recurse to constructors under any other expression. */
            | _ => continue(e)
            },
        ~f_pat=
          (continue, p) =>
            switch (p.term) {
            | Constructor(_) => P.constructor(ctr_name, None)
            /* Recurse to constructors under any other pattern. */
            | _ => continue(p)
            },
        ~f_typ=(continue, ty) => named(variant, ty, continue),
        e,
      );
    };
    let branch = (variant, operand) => {
      let other =
        switch (variant) {
        | `Builtin => E.constructor("None", None)
        | `User => E.asc(E.empty_hole(), T.var("Choice"))
        | `Recursive => E.asc(E.empty_hole(), T.var("Rec"))
        | `Module => E.asc(E.empty_hole(), alias_path("Opt"))
        | `Abstract => E.asc(E.empty_hole(), signature())
        | `Functor => E.asc(E.empty_hole(), functor_type())
        };
      E.if_(E.bool(true), operand, other);
    };
    let choice = Test_Statics_Prelude.parse_typ("+ Yes(Number) + No");
    let rec_def =
      Test_Statics_Prelude.parse_typ("+ RecNil + RecCons(Number, Rec)");
    let declared = e =>
      E.ty_alias(
        TP.var("Number"),
        T.int(),
        E.ty_alias(TP.var("Choice"), choice, e),
      );
    let wrap_program = body =>
      declared(
        E.ty_alias(
          TP.var("Rec"),
          rec_def,
          E.module_exp(
            MP.var("AliasMod"),
            E.module_([
              M.mod_type(TP.var("T"), T.var("Number")),
              M.mod_type(TP.var("Opt"), option_of(T.var("Choice"))),
              M.mod_type(TP.var("J"), T.var("JSON")),
            ]),
            body,
          ),
        ),
      );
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
    let aim = name => QuickAndSlow.aim(~minimum=40, "branches with " ++ name);
    let inserted =
      QuickAndSlow.aim(~minimum=500, "branches with an inserted cast");
    let variants = [
      (`Builtin, aim("Option")),
      (`User, aim("a user alias")),
      (`Recursive, aim("a recursive alias")),
      (`Module, aim("a module type path")),
      (`Abstract, aim("an abstract type")),
      (`Functor, aim("a functor type")),
    ];
    let case_arb = (exp_arb: QCheck.arbitrary(Exp.t)) =>
      QCheck.make(
        ~print=((_, _, _, e)) => QCheck_Util.show_core_exp(e),
        QCheck.Gen.(
          pair(oneof_list(variants), exp_arb.gen)
          |> map((((variant, aim), e)) => {
               let operand = E.asc(with_aliases(variant, e), T.empty_hole());
               let body = branch(variant, operand);
               (aim, operand, body, wrap_program(body));
             })
        ),
      );
    let quick_cases =
      case_arb(QCheck_Util.arb_exp(~minimal_idents=true, 20));
    let slow_cases =
      QuickAndSlow.is_quick_run ? quick_cases : case_arb(slow_exp_arb());
    let names_none = e => {
      let named = with_aliases(`User, e);
      let ascribed = Exp.fresh(Asc(named, T.var("Number")));
      List.iter([e, declared(named), declared(ascribed)], ~f=program =>
        elaboration_has_no_unresolved_type_names(dhexp_of_uexp(program))
      );
      true;
    };
    [
      QCheck_alcotest.to_alcotest(
        ~speed_level=`Quick,
        QCheck.Test.make(
          ~name="No type in an elaborated term names an alias",
          ~count=50,
          QCheck_Util.arb_exp(~minimal_idents=true, 20),
          names_none,
        ),
      ),
      ...QuickAndSlow.law(
           ~quick=15,
           ~count=2000,
           ~slow_cases=QCheck_Util.arb_exp_full(),
           "No type in an elaborated term names an alias, of every form",
           QCheck_Util.arb_exp_full(~fuel=2, ()),
           names_none,
         ),
    ]
    @ QuickAndSlow.law(
        ~quick=6,
        /* Keep the same slow draws when tuning the quick budget. */
        ~parts=9,
        ~count=500,
        ~slow_cases,
        ~aims=[inserted, ...List.map(variants, ~f=snd)],
        "Elaborated types are closed and branch casts have the result type",
        quick_cases,
        ((aim, operand, body, program)) => {
          let (info, elab) = statics_of(program);
          elaboration_has_no_unresolved_type_names(elab);
          branch_cast_has_result_type(info, body, operand, elab);
          QuickAndSlow.reach(inserted);
          QuickAndSlow.reach(aim);
          true;
        },
      );
  };

  /* As [names_no_alias], of a program with an error of its own. */
  let erroneous_names_no_alias = (name: string, src: string) =>
    test_case("No alias in the elaboration of " ++ name, `Quick, () =>
      check(
        list(string),
        "names",
        [],
        unresolved_type_names(dhexp_of_uexp(parse_exp(src))),
      )
    );

  let alias_tests = [
    erroneous_names_no_alias(
      "an annotation on a malformed fact name",
      "type Number = Int in theorem _ : Number = true in ()",
    ),
    erroneous_names_no_alias(
      "a free annotation on a malformed fact name",
      "theorem [] : x = true in ()",
    ),
    erroneous_names_no_alias(
      "a free type name in a theorem statement",
      "theorem t = use x in () in ()",
    ),
    erroneous_names_no_alias(
      "a local annotation inside a tuple in a fact name",
      "type A = Bool in theorem (x, y : A) = true in ()",
    ),
    erroneous_names_no_alias(
      "a sum with an entry that is no constructor",
      "type T = Int in () @<(+ [T])>",
    ),
    erroneous_names_no_alias(
      "a parameterized sum with an entry that is no constructor",
      "type T(a) = + [a] + A(a) in () @<T(Int)>",
    ),
    names_no_alias(
      "a constructor and a constructor pattern",
      "type T = + A(Int) in type S = T in let x : S = A(1) in case x | A(n) => A(n) end",
    ),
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
    /* The type in a branch, a list or a type application reaches runtime. */
    names_no_alias(
      "a list with builtin Option alias",
      "let v : ? = Some(3) in [v, None]",
    ),
    names_no_alias(
      "an if branch with builtin Option alias",
      "let v : ? = Some(3) in if true then v else None",
    ),
    names_no_alias(
      "a case branch with builtin Option alias",
      "let v : ? = Some(3) in case 1 | 1 => v | _ => None end",
    ),
    names_no_alias(
      "a cons onto a tail with builtin Option alias",
      "let v : ? = Some(3) in None :: [v]",
    ),
    names_no_alias(
      "a parameter and type application with builtin Option alias",
      "let v : ? = Some(3) in ((fun (o : Option(Int)) -> o)(v), (typfun X -> fun (x : X) -> x)@<Option(Int)>(v))",
    ),
    names_no_alias(
      "written ascriptions with builtin Ord and JSON aliases",
      "let v : ? = Lt in (v : (Option(Int), [Ord], JSON))",
    ),
    names_no_alias(
      "a recursive alias in list, pattern ascription, and constructor",
      "type R = + N + C(Int, R) in let v : ? = N in let (r : R) = v in ([v, C(1, N)], case r | C(_, N) => 1 | _ => 2 end)",
    ),
    names_no_alias(
      "a module type alias wrapping builtin Option and JSON",
      "module M = { type T = Option(Int); type J = JSON; let x : T = (Some(1) : ?) } in let y : ? = Null in (M.x, (y : M.J))",
    ),
    names_no_alias(
      "a module with builtin aliases cast through ?",
      "let m : { let o : Option(Int); let j : JSON; let r : Ord } = ({ let o = Some(1); let j = Null; let r = Lt } : ?) in (m.o, m.j, m.r)",
    ),
    names_no_alias(
      "a signature with a hidden type inside Option",
      "type S = { type U; let opt : Option(U) } in fun (m : S) -> m",
    ),
    names_no_alias(
      "a functor over a signature with a hidden type",
      "type S = { type U; let opt : Option(U) } in module F(X : S) : S = X in (F : S -> S)",
    ),
    names_no_alias(
      ~elaborates_to_itself=false,
      "a fixpoint of a function",
      "type T = Int -> Int in (fix (f : T) -> fun x -> x)(1)",
    ),
  ];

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

  /* What says more than it has to is cast where it is kept, as that says what it
     is, and not where it is only taken (StaticsBase.ascribe_parts). So with an
     entry of a tuple. */
  let passed_on =
    test_case(
      "An argument that says more than it has to is cast where it is kept",
      `Quick,
      () => {
        let argument = (~of_) => {
          let rec find = (e: Exp.t) =>
            switch (e.term) {
            | Let(_, _, e) => find(e)
            | Ap(_, _, arg) => QCheck_Util.show_core_exp(arg)
            /* Not the program that is meant */
            | _ => fail("no application")
            };
          find(dhexp_of_uexp(parse_exp(of_)));
        };
        check(
          string,
          "of a function",
          "(l, v:Int)",
          argument(
            ~of_=
              "let f : ([?], Int) -> Int = fun _ -> 1 in let v : ? = 1 in let l = [1] in f(l, v)",
          ),
        );
        check(
          string,
          "of a constructor",
          "(l:[?], v:Int)",
          argument(
            ~of_=
              "type S = + C([?], Int) in let v : ? = 1 in let l = [1] in C(l, v)",
          ),
        );
      },
    );

  /* No parser marks an argument so, and a function applied to it asks for
     nothing: checked again, the hole it becomes asks for nothing either. */
  let stray_deferral_as_argument =
    test_case(
      "A stray deferral among the arguments leaves no slot open",
      `Quick,
      () => {
        module P = IdTagged.FreshGrammar.Pat;
        let int_ty = IdTagged.FreshGrammar.Typ.int();
        let stray = E.deferral(OutsideAp);
        let ap =
          E.(
            deferred_ap(
              fn(
                P.tuple([
                  P.asc(P.var("x"), int_ty),
                  P.asc(P.var("y"), int_ty),
                ]),
                var("x"),
                None,
                None,
              ),
              [stray, deferral(InAp)],
            )
          );
        let type_in = (info_map, e) =>
          Typ.show(elaborated_type(info_map, e));
        let (info_map, elab) = statics_of(ap);
        let (again, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(None), elab);
        check_marks([IsDeferral(OutsideAp)], stray, info_map);
        switch (DHExp.strip_ascriptions(elab).term) {
        | DeferredAp(_, [first, _]) =>
          check(
            dhexp_typ,
            "stray argument",
            E.empty_hole(),
            TupleEntry.value(first),
          )
        | _ => fail("expected a deferred application of two arguments")
        };
        let expected =
          Typ.show(
            IdTagged.FreshGrammar.Typ.arrow(int_ty, int_ty)
            |> Typ.all_ids_temp,
          );
        check(string, "type", expected, type_in(info_map, ap));
        check(
          string,
          "type when checked again",
          expected,
          type_in(again, elab),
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
        check(elaboration, "elaborated again", elaborated, again);
      },
    );

  let tests =
    [
      passed_on,
      stray_deferral_as_argument,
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
    ]
    @ no_alias_in_any_elaboration
    @ alias_tests;
};

let tests = [
  ("Elaboration tests", PlainTests.tests @ RuntimeSafeElaboration.tests),
  ("Embedded types", EmbeddedTypes.tests),
  ("Menhir elaboration tests", MenhirElaborationTests.tests),
];
