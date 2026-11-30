open Test_Statics_Prelude;
open Alcotest;
open Language;
open TypExpectation;
open Poly;

/* Direct-API helper for exercising `utyp_to_info_map` against a given
   `TypExpectation.t`. Relocated from the old test/Test_Info.re; these tests
   are still the most direct way to check per-typ-position status without
   threading the specific expectation through concrete syntax. */
module DeriveTypStatus = {
  let show_typ_status =
      ((marks, ok): (list(Mark.t), option(Message.ok_typ))): string =>
    "{"
    ++ [%derive.show: list(Mark.t)](marks)
    ++ ", "
    ++ [%derive.show: option(Message.ok_typ)](ok)
    ++ "}";

  let equal_typ_status =
      (
        (m1, o1): (list(Mark.t), option(Message.ok_typ)),
        (m2, o2): (list(Mark.t), option(Message.ok_typ)),
      )
      : bool =>
    m1 == m2 && o1 == o2;

  let derive = (ctx: Ctx.t, expects: TypExpectation.t, ty: Typ.t) => {
    let (_, m) =
      Statics.utyp_to_info_map(
        ~ctx,
        ~expects,
        ~ancestors=[],
        ty,
        Statics.Map.empty,
      );
    switch (Statics.Map.lookup_typ(Typ.rep_id(ty), m)) {
    | Some(info) =>
      let ok =
        switch (info.message) {
        | Some(Message.TypOk(ok)) => Some(ok)
        | _ => None
        };
      (info.marks, ok);
    | None => ([], None)
    };
  };
};

let typ_status_testable =
  testable(
    Fmt.using(DeriveTypStatus.show_typ_status, Fmt.string),
    DeriveTypStatus.equal_typ_status,
  );

let derive_typ_tests = [
  test_case(
    "Typ meet on polymorphic types",
    `Quick,
    () => {
      let status =
        DeriveTypStatus.derive(
          Builtins.ctx_init(Some(Int)),
          TypeExpected,
          Unknown(Hole(Invalid("x"))) |> Typ.temp,
        );

      check(
        typ_status_testable,
        "Bad token",
        ([Mark.BadToken("x")], None),
        status,
      );
    },
  ),
  /* Unknown(EmptyHole) */
  test_case(
    "EmptyHole under LabelExpected => EmptyLabel",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Unknown(Hole(EmptyHole)) |> Typ.temp;
      let status =
        DeriveTypStatus.derive(ctx, LabelExpected(Unique, []), ty);
      check(
        typ_status_testable,
        "Empty label",
        ([], Some(Message.EmptyLabel)),
        status,
      );
    },
  ),
  test_case(
    "EmptyHole under TypeExpected => Type(ty)",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Unknown(Hole(EmptyHole)) |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Type of EmptyHole",
        ([], Some(Message.Type(ty))),
        status,
      );
    },
  ),
  /* Unknown(MultiHole) */
  test_case(
    "MultiHole => ParseFailure",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Unknown(Hole(MultiHole([]))) |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Parse failure",
        ([Mark.TypParseFailure], None),
        status,
      );
    },
  ),
  /* Var(name) with TypeExpected cases */
  test_case(
    "Var alias under TypeExpected => TypeAlias",
    `Quick,
    () => {
      let ctx0 = Builtins.ctx_init(Some(Int));
      let ctx =
        Ctx.extend_alias(ctx0, "A", Id.invalid, Atom(Int) |> Typ.temp);
      let ty = Var("A") |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Alias is a type",
        (
          [],
          Some(Message.TypeAlias("A", Typ.weak_head_normalize(ctx, ty))),
        ),
        status,
      );
    },
  ),
  test_case(
    "Free type var under TypeExpected => FreeTypeVariable",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Var("X") |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Free type variable",
        ([Mark.TypFreeTypeVariable("X")], None),
        status,
      );
    },
  ),
  test_case(
    "Abstract tvar under TypeExpected => Type(Var)",
    `Quick,
    () => {
      let ctx0 = Builtins.ctx_init(Some(Int));
      let ctx =
        Ctx.extend_tvar(
          ctx0,
          {
            name: "T",
            id: Id.invalid,
            kind: Abstract,
          },
        );
      let ty = Var("T") |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Abstract type variable",
        ([], Some(Message.Type(Var("T") |> Typ.temp))),
        status,
      );
    },
  ),
  test_case(
    "Var non-label under LabelExpected => WantLabel",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Var("A") |> Typ.temp; /* not an alias in this ctx */
      let status =
        DeriveTypStatus.derive(ctx, LabelExpected(Unique, []), ty);
      check(
        typ_status_testable,
        "WantLabel",
        ([Mark.TypWantLabel], None),
        status,
      );
    },
  ),
  /* Var(name) with Constructor/VariantExpected */
  test_case(
    "Var under ConstructorExpected Unique => Variant(name, sum)",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let sum_ty = Option.value_exn(Ctx.lookup_alias(ctx, "Option"));
      let ty = Var("Some") |> Typ.temp;
      check(
        typ_status_testable,
        "Variant unique",
        ([], Some(Message.Variant("Some", sum_ty))),
        DeriveTypStatus.derive(ctx, ConstructorExpected(Unique, sum_ty), ty),
      );
      check(
        typ_status_testable,
        "Variant unique",
        ([], Some(Message.Variant("Some", sum_ty))),
        DeriveTypStatus.derive(ctx, VariantExpected(Unique, sum_ty), ty),
      );
    },
  ),
  test_case(
    "Var under ConstructorExpected Duplicate => DuplicateConstructor",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let sum_ty = Option.value_exn(Ctx.lookup_alias(ctx, "Option"));
      let ty = Var("Some") |> Typ.temp;
      check(
        typ_status_testable,
        "Duplicate constructor",
        ([Mark.TypDuplicateConstructor("Some")], None),
        DeriveTypStatus.derive(
          ctx,
          ConstructorExpected(Duplicate, sum_ty),
          ty,
        ),
      );
      check(
        typ_status_testable,
        "Duplicate constructor variant",
        ([Mark.TypDuplicateConstructor("Some")], None),
        DeriveTypStatus.derive(ctx, VariantExpected(Duplicate, sum_ty), ty),
      );
    },
  ),
  /* Label(name) term cases */
  test_case(
    "Label under TypeExpected => Type(ty)",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("a") |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Label as type",
        ([], Some(Message.Type(ty))),
        status,
      );
    },
  ),
  test_case(
    "Label under LabelExpected Unique => Type(ty)",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("a") |> Typ.temp;
      let status =
        DeriveTypStatus.derive(ctx, LabelExpected(Unique, []), ty);
      check(
        typ_status_testable,
        "Label ok",
        ([], Some(Message.Type(ty))),
        status,
      );
    },
  ),
  test_case(
    "Label under LabelExpected Duplicate (present) => Duplicate",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("a") |> Typ.temp;
      let dupes = ["a", "b"];
      let status =
        DeriveTypStatus.derive(ctx, LabelExpected(Duplicate, dupes), ty);
      check(
        typ_status_testable,
        "Duplicate label",
        ([Mark.DuplicateLabel("a", ty)], None),
        status,
      );
    },
  ),
  test_case(
    "Label under LabelExpected Duplicate (absent) => WantLabel",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("a") |> Typ.temp;
      let status =
        DeriveTypStatus.derive(ctx, LabelExpected(Duplicate, ["x"]), ty);
      check(
        typ_status_testable,
        "WantLabel when not expected duplicate",
        ([Mark.TypWantLabel], None),
        status,
      );
    },
  ),
  test_case(
    "Label under LabelProjectionExpected (included) => Type(ty)",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("p") |> Typ.temp;
      let status =
        DeriveTypStatus.derive(
          ctx,
          LabelProjectionExpected(Some(["p", "q"])),
          ty,
        );
      check(
        typ_status_testable,
        "Projection ok",
        ([], Some(Message.Type(ty))),
        status,
      );
    },
  ),
  test_case(
    "Label under LabelProjectionExpected (not included) => InvalidLabel",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("p") |> Typ.temp;
      let labels = ["x", "y"];
      let status =
        DeriveTypStatus.derive(
          ctx,
          LabelProjectionExpected(Some(labels)),
          ty,
        );
      check(
        typ_status_testable,
        "Invalid projection label",
        ([Mark.InvalidLabel("p", labels)], None),
        status,
      );
    },
  ),
  test_case(
    "Label under ConstructorExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("a") |> Typ.temp;
      let sum_ty = Option.value_exn(Ctx.lookup_alias(ctx, "Option"));
      let status =
        DeriveTypStatus.derive(ctx, ConstructorExpected(Unique, sum_ty), ty);
      check(
        typ_status_testable,
        "Label where constructor expected",
        ([Mark.TypWantConstructorFoundType(ty)], None),
        status,
      );
    },
  ),
  test_case(
    "Label under VariantExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("a") |> Typ.temp;
      let sum_ty = Option.value_exn(Ctx.lookup_alias(ctx, "Option"));
      let status =
        DeriveTypStatus.derive(ctx, VariantExpected(Unique, sum_ty), ty);
      check(
        typ_status_testable,
        "Label where variant expected",
        ([Mark.TypWantConstructorFoundType(ty)], None),
        status,
      );
    },
  ),
  /* Default branch on other types */
  test_case(
    "Other type under TypeExpected => Type(ty)",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Atom(Int) |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Atom type ok",
        ([], Some(Message.Type(ty))),
        status,
      );
    },
  ),
  test_case(
    "Other type under LabelExpected => WantLabel",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Atom(Int) |> Typ.temp;
      let status =
        DeriveTypStatus.derive(ctx, LabelExpected(Unique, []), ty);
      check(
        typ_status_testable,
        "WantLabel for non-label",
        ([Mark.TypWantLabel], None),
        status,
      );
    },
  ),
  test_case(
    "Other type under LabelProjectionExpected => WantLabel",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Atom(Int) |> Typ.temp;
      let status =
        DeriveTypStatus.derive(
          ctx,
          LabelProjectionExpected(Some(["a"])),
          ty,
        );
      check(
        typ_status_testable,
        "WantLabel for non-label (projection)",
        ([Mark.TypWantLabel], None),
        status,
      );
    },
  ),
  test_case(
    "Other type under ConstructorExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Atom(Int) |> Typ.temp;
      let sum_ty = Option.value_exn(Ctx.lookup_alias(ctx, "Option"));
      let status =
        DeriveTypStatus.derive(ctx, ConstructorExpected(Unique, sum_ty), ty);
      check(
        typ_status_testable,
        "Constructor expected elsewhere",
        ([Mark.TypWantConstructorFoundType(ty)], None),
        status,
      );
    },
  ),
];

let warned = item => Some(Warnings([item]));
let mismatch = (ana, syn) =>
  Some(
    Marks([
      ExpectationMismatch({
        ana,
        syn,
      }),
    ]),
  );

let tests = (
  "Statics.Types",
  [
    fully_consistent_typecheck(
      "Type alias works for typfun variable",
      {|typfun a -> fun y ->
  let x :a =  ? in
  type F = a in
  x : F|},
      Some(
        FTemp.(
          Typ.(poly(TPat.var("a"), arrow(unknown(Internal), var("a"))))
        ),
      ),
    ),
    test_case(
      "A self-referential alias is warned and does not loop (#1621)",
      `Quick,
      () =>
      annotated_tree_test(
        ~source="type y = y in type ? = y in ?",
        "Marks and warnings",
        FTemp.Typ.unknown(Internal),
        FIError.Exp.(
          ty_alias(
            FIError.TPat.var(~ann=warned(TPat(NonContractive("y"))), "y"),
            FIError.Typ.var("y"),
            ty_alias(
              FIError.TPat.empty_hole(),
              FIError.Typ.var("y"),
              empty_hole(),
            ),
          )
        ),
      )
    ),
    test_case(
      "No value has a type defined as itself",
      `Quick,
      () => {
        let t = FTemp.Typ.var("T");
        let loop = FTemp.Typ.(rec_(FTemp.TPat.var("T"), var("T")));
        annotated_tree_test(
          ~source=
            "type T = T in let a : T = 1 in let b : T = [1] in let c : T = fun (x : Int) -> x in (a, b, c)",
          "Marks and warnings",
          FTemp.Typ.(prod([loop, loop, loop])),
          FIError.Exp.(
            ty_alias(
              FIError.TPat.var(
                ~ann=warned(TPat(NonContractive("T"))),
                "T",
              ),
              FIError.Typ.var("T"),
              let_(
                FIError.Pat.(asc(var("a"), FIError.Typ.var("T"))),
                int(~ann=mismatch(t, FTemp.Typ.int()), 1),
                let_(
                  FIError.Pat.(asc(var("b"), FIError.Typ.var("T"))),
                  list_lit(
                    ~ann=mismatch(t, FTemp.Typ.(list(int()))),
                    [int(1)],
                  ),
                  let_(
                    FIError.Pat.(asc(var("c"), FIError.Typ.var("T"))),
                    fn(
                      ~ann=mismatch(t, FTemp.Typ.(arrow(int(), int()))),
                      FIError.Pat.(
                        parens(asc(var("x"), FIError.Typ.int()))
                      ),
                      var("x"),
                      None,
                      None,
                    ),
                    parens(tuple([var("a"), var("b"), var("c")])),
                  ),
                ),
              ),
            )
          ),
        );
      },
    ),
    test_case(
      "A variable or hole of a type defined as itself is that type",
      `Quick,
      () => {
        let loop = FTemp.Typ.(rec_(FTemp.TPat.var("T"), var("T")));
        annotated_tree_test(
          ~source="type T = T in fun (x : T) -> ((x : T), (? : T))",
          "Marks and warnings",
          FTemp.Typ.(arrow(loop, prod([loop, loop]))),
          FIError.Exp.(
            ty_alias(
              FIError.TPat.var(
                ~ann=warned(TPat(NonContractive("T"))),
                "T",
              ),
              FIError.Typ.var("T"),
              fn(
                FIError.Pat.(parens(asc(var("x"), FIError.Typ.var("T")))),
                parens(
                  tuple([
                    parens(asc(var("x"), FIError.Typ.var("T"))),
                    parens(asc(empty_hole(), FIError.Typ.var("T"))),
                  ]),
                ),
                None,
                None,
              ),
            )
          ),
        );
      },
    ),
    // https://github.com/hazelgrove/hazel/issues/2570: goes red once type
    // aliases resolve lexically (#2686).
    test_case(
      "Known Bug: an alias that reaches itself through another alias loops",
      `Quick,
      () =>
      Alcotest.match_raises(
        "statics",
        fun
        | Failure(msg) =>
          String.is_prefix(msg, ~prefix="weak_head_normalize exceeded")
        | _ => false,
        () =>
        ignore(statics(parse_exp("type y = x in type x = y in (1 : y)")))
      )
    ),
    test_case(
      // https://github.com/hazelgrove/hazel/issues/1624

        "Coverage.all_ctrs_of_typ no infinite recursion on nested non-productive Rec",
        `Quick,
        () => {
          let rec_type =
            FTemp.Typ.(
              rec_(
                FTemp.TPat.var("x"),
                rec_(FTemp.TPat.var("y"), var("x")),
              )
            );
          let mismatch =
            Marks([
              ExpectationMismatch({
                ana: rec_type,
                syn: FTemp.Typ.prod([]),
              }),
            ]);
          annotated_tree_test(
            "fun (() : rec x -> rec y -> x) -> []",
            FTemp.Typ.(arrow(rec_type, list(unknown(Internal)))),
            FIError.Exp.(
              fn(
                FIError.Pat.(
                  asc(
                    tuple(~ann=Some(mismatch), []),
                    FIError.Typ.(
                      rec_(
                        ~ann=warned(Typ(NonContractive("x"))),
                        FIError.TPat.var("x"),
                        rec_(FIError.TPat.var("y"), var("x")),
                      )
                    ),
                  )
                ),
                list_lit([]),
                None,
                None,
              )
            ),
          );
        },
      ),
    test_case(
      // https://github.com/hazelgrove/hazel/issues/2235

        "Coverage.all_ctrs_of_typ no infinite recursion on Rec with hole binder",
        `Quick,
        () => {
          let rec_type =
            FTemp.Typ.(
              rec_(
                FTemp.TPat.var("x"),
                rec_(FTemp.TPat.empty_hole(), var("x")),
              )
            );
          let mismatch =
            Marks([
              ExpectationMismatch({
                ana: rec_type,
                syn: FTemp.Typ.prod([]),
              }),
            ]);
          annotated_tree_test(
            "fun (() : rec x -> rec ? -> x) -> 132032.832758",
            FTemp.Typ.(arrow(rec_type, float())),
            FIError.Exp.(
              fn(
                FIError.Pat.(
                  asc(
                    tuple(~ann=Some(mismatch), []),
                    FIError.Typ.(
                      rec_(
                        ~ann=warned(Typ(NonContractive("x"))),
                        FIError.TPat.var("x"),
                        rec_(FIError.TPat.empty_hole(), var("x")),
                      )
                    ),
                  )
                ),
                float(132032.832758),
                None,
                None,
              )
            ),
          );
        },
      ),
    skip_known_bug(
      "all_ctrs_of_type called with a non-normalized type", // https://github.com/hazelgrove/hazel/issues/1626
      {|fun (?: (Float((+ A(Bool))))) -> ""|},
    ),
    // These overflowed Typ.normalize and raised Not_found respectively, so
    // reaching a type at all is the regression being pinned.
    synthesizes(
      "self-referential type alias in a pattern annotation (#1623)",
      {|type y = y -> ? in fun (A: (y)) -> a|},
      Some(
        FTemp.Typ.(
          arrow(
            rec_(
              FTemp.TPat.var("y"),
              arrow(var("y"), unknown(Hole(EmptyHole))),
            ),
            unknown(Internal),
          )
        ),
      ),
    ),
    synthesizes(
      "nested rec types over a sum hole (#1999)",
      {|let (B: ((rec ? -> (rec ? -> (+ ?))))) = A in a|},
      Some(FTemp.Typ.unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "A constructor checks against a sum under nested rec binders",
      "let v : rec x -> rec y -> + A + B(x) = B(A) in 1",
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "An alias over a written rec type has the sum's constructors",
      "type T = rec y -> + A + B(T) in let v : T = B(A) in case v | A => 0 | B(_) => 1 end",
      Some(FTemp.Typ.int()),
    ),
    inconsistent_typecheck(
      "A recursive occurrence under a differently named binder is not a hole",
      parse_exp("fun (f : rec a -> (a, Int)) -> (f : rec b -> (Bool, Int))"),
    ),
    inconsistent_typecheck(
      "A name free beside a hole binder is not the other type's bound variable",
      parse_exp(
        "type x = Int in fun (f : rec x -> (x, Int)) -> (f : rec ? -> (x, Int))",
      ),
    ),
    inconsistent_typecheck(
      "Renaming one recursive type's binder to the other's captures no free name",
      parse_exp(
        "type b = Int in fun (f : rec b -> (b, b)) -> (f : rec a -> (a, b))",
      ),
    ),
    inconsistent_typecheck(
      "Renaming one polymorphic type's binder to the other's captures no free name",
      parse_exp("type b = Int in fun (f : poly b -> b) -> (f : poly a -> b)"),
    ),
    fully_consistent_typecheck(
      "A type application checks against an arrow type",
      "let f : poly a -> a -> a = typfun a -> fun x -> x in let g : Int -> Int = f@<Int> in g(1)",
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "A tuple checks against a recursive alias and destructures through its unrolling",
      "type T = (T, Int) in let x : T = (?, 3) in let (a, b) = x in b",
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "A function checks against a recursive arrow alias, recursively, and applies through it",
      "type T = Int -> T in let f : T = fun x -> f(x) in f(1)",
      Some(FTemp.(Typ.(rec_(TPat.var("T"), arrow(int(), var("T")))))),
    ),
    fully_consistent_typecheck(
      "A labeled tuple is rearranged against a recursive alias through its unrolling",
      "type T = (next=T, val=Int) in let x : T = (val=3, next=?) in let (next=n, val=v) = x in v",
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "A recursive alias checks against its other phase",
      "type A = Int -> Int -> A in let f : A = fun x -> fun y -> f in let g : Int -> A = f in 0",
      Some(FTemp.Typ.int()),
    ),
    test_case(
      "A written self-loop is warned where it is written and meets no other type",
      `Quick,
      () => {
        let loop = FTemp.Typ.(rec_(FTemp.TPat.var("x"), var("x")));
        annotated_tree_test(
          ~source="fun (y : rec x -> x) -> (y : Int)",
          "Marks and warnings",
          FTemp.Typ.(arrow(loop, int())),
          FIError.Exp.(
            fn(
              FIError.Pat.(
                parens(
                  asc(
                    var("y"),
                    FIError.Typ.(
                      rec_(
                        ~ann=warned(Typ(NonContractive("x"))),
                        FIError.TPat.var("x"),
                        var("x"),
                      )
                    ),
                  ),
                )
              ),
              parens(
                asc(
                  var(~ann=mismatch(FTemp.Typ.int(), loop), "y"),
                  FIError.Typ.int(),
                ),
              ),
              None,
              None,
            )
          ),
        );
      },
    ),
    test_case(
      "A self-loop in parentheses is warned and does not loop",
      `Quick,
      () => {
        let loop = FTemp.Typ.(rec_(FTemp.TPat.var("x"), parens(var("x"))));
        annotated_tree_test(
          ~source="fun (y : rec x -> (x)) -> (y : Int)",
          "Marks and warnings",
          FTemp.Typ.(arrow(loop, int())),
          FIError.Exp.(
            fn(
              FIError.Pat.(
                parens(
                  asc(
                    var("y"),
                    FIError.Typ.(
                      rec_(
                        ~ann=warned(Typ(NonContractive("x"))),
                        FIError.TPat.var("x"),
                        parens(var("x")),
                      )
                    ),
                  ),
                )
              ),
              parens(
                asc(
                  var(~ann=mismatch(FTemp.Typ.int(), loop), "y"),
                  FIError.Typ.int(),
                ),
              ),
              None,
              None,
            )
          ),
        );
      },
    ),
    test_case(
      "A self-loop under a binder is warned for the binder it loops to",
      `Quick,
      () => {
        let ty =
          FTemp.Typ.(
            rec_(FTemp.TPat.var("x"), rec_(FTemp.TPat.var("y"), var("x")))
          );
        annotated_tree_test(
          ~source="fun (f : rec x -> rec y -> x) -> f",
          "Marks and warnings",
          FTemp.Typ.arrow(ty, ty),
          FIError.Exp.(
            fn(
              FIError.Pat.(
                parens(
                  asc(
                    var("f"),
                    FIError.Typ.(
                      rec_(
                        ~ann=warned(Typ(NonContractive("x"))),
                        FIError.TPat.var("x"),
                        rec_(FIError.TPat.var("y"), var("x")),
                      )
                    ),
                  ),
                )
              ),
              var("f"),
              None,
              None,
            )
          ),
        );
      },
    ),
    test_case(
      "A self-loop under a vacuous binder is warned only for the inner binder",
      `Quick,
      () => {
        let ty =
          FTemp.Typ.(
            rec_(FTemp.TPat.var("x"), rec_(FTemp.TPat.var("y"), var("y")))
          );
        annotated_tree_test(
          ~source="fun (f : rec x -> rec y -> y) -> f",
          "Marks and warnings",
          FTemp.Typ.arrow(ty, ty),
          FIError.Exp.(
            fn(
              FIError.Pat.(
                parens(
                  asc(
                    var("f"),
                    FIError.Typ.(
                      rec_(
                        FIError.TPat.var("x"),
                        rec_(
                          ~ann=warned(Typ(NonContractive("y"))),
                          FIError.TPat.var("y"),
                          var("y"),
                        ),
                      )
                    ),
                  ),
                )
              ),
              var("f"),
              None,
              None,
            )
          ),
        );
      },
    ),
    test_case(
      "A self-loop to a shadowing binder is warned only for that binder",
      `Quick,
      () => {
        let ty =
          FTemp.Typ.(
            rec_(FTemp.TPat.var("x"), rec_(FTemp.TPat.var("x"), var("x")))
          );
        annotated_tree_test(
          ~source="fun (f : rec x -> rec x -> x) -> f",
          "Marks and warnings",
          FTemp.Typ.arrow(ty, ty),
          FIError.Exp.(
            fn(
              FIError.Pat.(
                parens(
                  asc(
                    var("f"),
                    FIError.Typ.(
                      rec_(
                        FIError.TPat.var("x"),
                        rec_(
                          ~ann=warned(Typ(NonContractive("x"))),
                          FIError.TPat.var("x"),
                          var("x"),
                        ),
                      )
                    ),
                  ),
                )
              ),
              var("f"),
              None,
              None,
            )
          ),
        );
      },
    ),
    inconsistent_typecheck(
      "An argument is checked against the parameter type of a recursive arrow alias",
      parse_exp("type T = Int -> T in fun (f : T) -> f(true)"),
    ),
    fully_consistent_typecheck(
      "A constructor argument checks against a recursive alias through its unrolling",
      "type T = (T, Int) in type L = + C(T) in let v : L = C(?, 2) in 0",
      Some(FTemp.Typ.int()),
    ),
    /* (^ticket(915), trial/915-cells-types) Cell(T) and Act(T), builtin types with a parameter, invariant in it */
    fully_consistent_typecheck(
      "A cell annotated Cell(Float)",
      "let c : Cell(Float) = cell(floats32(1), 0) in 1",
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "A Cell(Float) annotation is the variable's type",
      "let c : Cell(Float) = cell(floats32(1), 0) in c",
      Some(FTemp.Typ.named("Cell", [FTemp.Typ.float()])),
    ),
    fully_consistent_typecheck(
      "A step's result annotated Act(())",
      "let a = floats32(2) in let w : (Int, Float) -> Act(()) = fun (i, v) -> set(cell(a, i), v) in let m : Act(()) = bind(w(0, 1.), fun _ -> each(0, 2, fun i -> w(i, 2.))) in 1",
      Some(FTemp.Typ.int()),
    ),
    inconsistent_typecheck(
      "An Int is not an Act(Int)",
      parse_exp("let x : Act(Int) = 3 in x"),
    ),
    inconsistent_typecheck(
      "Act(Int) is not Act(Float)",
      parse_exp("let m : Act(Int) = pure(1) in let n : Act(Float) = m in 1"),
    ),
    inconsistent_typecheck(
      "A set answers (), not Int",
      parse_exp(
        "let a = floats32(1) in let m : Act(Int) = set(cell(a, 0), 1.) in 1",
      ),
    ),
    inconsistent_typecheck(
      "A Cell(Float) is not an Act(Float)",
      parse_exp(
        "let c : Cell(Float) = cell(floats32(1), 0) in let m : Act(Float) = c in 1",
      ),
    ),
    /* (trial/915-cells-fields) a record that can be written, Obj(T); a run with a scope, run_in : forall a -> (forall s
       -> ST(s, a)) -> a, whose answer's type is chosen outside the scope s, so an array made in the run cannot be it */
    fully_consistent_typecheck(
      "An object annotated Obj(T), a field's cell Cell(Int)",
      {|let o : Obj((x = Int, y = Float)) = obj((x = 1, y = 2.)) in let c : Cell(Int) = field(o, "x") in 1|},
      Some(FTemp.Typ.int()),
    ),
    inconsistent_typecheck(
      "A field is named by a String",
      parse_exp({|let o = obj((x = 1)) in field(o, 1)|}),
    ),
    inconsistent_typecheck(
      "Obj(T) is not Cell(T)",
      parse_exp(
        {|let o : Obj((x = Int)) = obj((x = 1)) in let c : Cell((x = Int)) = o in 1|},
      ),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "A run with a scope answers the type it is applied to",
      "run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(s)>@<Float>(floats32_in@<s>(2), fun a -> lift_in@<s>@<Float>(get(cell(a, 0)))))",
      Some(FTemp.Typ.float()),
    ),
    inconsistent_typecheck(
      "An array made in a run with a scope is not its answer",
      parse_exp("run_in@<Float>(typfun s -> floats32_in@<s>(2))"),
    ),
    inconsistent_typecheck(
      "An array made in a run with a scope is not its answer, through a bind",
      parse_exp(
        "run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(s)>@<Floats32In(s)>(floats32_in@<s>(2), fun a -> pure_in@<s>@<Floats32In(s)>(a)))",
      ),
    ),
    inconsistent_typecheck(
      "A run's answer type cannot name its scope",
      parse_exp("run_in@<Floats32In(s)>(typfun s -> floats32_in@<s>(2))"),
    ),
    inconsistent_typecheck(
      "An array of another scope is not one of this scope",
      parse_exp(
        "typfun t -> run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(t)>@<Float>(floats32_in@<s>(2), fun a -> pure_in@<s>@<Float>(1.)))",
      ),
    ),
    inconsistent_typecheck(
      "A cell of the scope is not a run's answer",
      parse_exp(
        "run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(s)>@<CellIn(s, Float)>(floats32_in@<s>(2), fun a -> pure_in@<s>@<CellIn(s, Float)>(cell_in@<s>(a, 0))))",
      ),
    ),
    inconsistent_typecheck(
      "A cell's type cannot name the scope outside it",
      parse_exp(
        "run_in@<CellIn(s, Float)>(typfun s -> bind_in@<s>@<Floats32In(s)>@<CellIn(s, Float)>(floats32_in@<s>(2), fun a -> pure_in@<s>@<CellIn(s, Float)>(cell_in@<s>(a, 0))))",
      ),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "A cell made by cell, of no scope, of an array of the scope gets out: cell's array is ?",
      "run_in@<Cell(Float)>(typfun s -> bind_in@<s>@<Floats32In(s)>@<Cell(Float)>(floats32_in@<s>(2), fun a -> pure_in@<s>@<Cell(Float)>(cell(a, 0))))",
      Some(FTemp.Typ.named("Cell", [FTemp.Typ.float()])),
    ),
    fully_consistent_typecheck(
      "The type hole lets an array out: the check is as strong as the types written",
      "let x = run_in@<?>(typfun s -> floats32_in@<s>(2)) in 1",
      Some(FTemp.Typ.int()),
    ),
    test_case(
      "Type parse failure",
      `Quick,
      () => {
        // This was https://github.com/hazelgrove/hazel/issues/1459 which used to crash statics
        let exp = parse_exp("type x = Int(Float) in let y : x =  1");
        let s = statics(exp);

        let errors = errors(s) |> List.map(~f=((_, ms)) => Marks(ms));

        check(
          list(testable_issue),
          "Has parse failure error",
          [Marks([Mark.TypParseFailure])],
          errors,
        );
      },
    ),
  ]
  @ derive_typ_tests,
);
