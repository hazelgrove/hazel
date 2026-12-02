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

  let derive = (ctx: Ctx.t, expects: TypExpectation.t, ty: SyntaxTerm.Typ.t) => {
    let (_, _, m) =
      Statics.utyp_to_info_map(
        ~ctx,
        ~expects,
        ~ancestors=[],
        ty,
        Statics.Map.empty,
      );
    switch (Statics.Map.lookup_typ(IdTagged.rep_id(ty), m)) {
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
          Unknown(Hole(Invalid("x"))) |> SyntaxTerm.Typ.temp,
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
    "EmptyHole under TypeExpected => Type(ty)",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Unknown(Hole(EmptyHole)) |> SyntaxTerm.Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Type of EmptyHole",
        ([], Some(Message.Type(computed(ty)))),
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
      let ty = Unknown(Hole(MultiHole([]))) |> SyntaxTerm.Typ.temp;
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
        Ctx.extend_alias(
          ctx0,
          TypVar.of_literal("A"),
          Id.invalid,
          computed(Atom(Int) |> SyntaxTerm.Typ.temp),
        );
      let ty = Var(TypVar.of_literal("A")) |> SyntaxTerm.Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Alias is a type",
        (
          [],
          Some(
            Message.TypeAlias(
              TypVar.of_literal("A"),
              Ty.weak_head_normalize(ctx, computed(ty)),
            ),
          ),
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
      let ty = Var(TypVar.of_literal("X")) |> SyntaxTerm.Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Free type variable",
        ([Mark.TypFreeTypeVariable(TypVar.of_literal("X"))], None),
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
            name: TypVar.of_literal("T"),
            id: Id.invalid,
            kind: Abstract,
          },
        );
      let ty = Var(TypVar.of_literal("T")) |> SyntaxTerm.Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Abstract type variable",
        (
          [],
          Some(
            Message.Type(
              computed(Var(TypVar.of_literal("T")) |> SyntaxTerm.Typ.temp),
            ),
          ),
        ),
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
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TypVar.of_literal("Option")),
        );
      let ty = Var(TypVar.of_literal("Some")) |> SyntaxTerm.Typ.temp;
      check(
        typ_status_testable,
        "Variant unique",
        (
          [],
          Some(Message.Variant(Constructor.of_literal("Some"), sum_ty)),
        ),
        DeriveTypStatus.derive(ctx, ConstructorExpected(Unique, sum_ty), ty),
      );
      check(
        typ_status_testable,
        "Variant unique",
        (
          [],
          Some(Message.Variant(Constructor.of_literal("Some"), sum_ty)),
        ),
        DeriveTypStatus.derive(ctx, VariantExpected(Unique, sum_ty), ty),
      );
    },
  ),
  test_case(
    "Var under ConstructorExpected Duplicate => DuplicateConstructor",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TypVar.of_literal("Option")),
        );
      let ty = Var(TypVar.of_literal("Some")) |> SyntaxTerm.Typ.temp;
      check(
        typ_status_testable,
        "Duplicate constructor",
        (
          [Mark.TypDuplicateConstructor(Constructor.of_literal("Some"))],
          None,
        ),
        DeriveTypStatus.derive(
          ctx,
          ConstructorExpected(Duplicate, sum_ty),
          ty,
        ),
      );
      check(
        typ_status_testable,
        "Duplicate constructor variant",
        (
          [Mark.TypDuplicateConstructor(Constructor.of_literal("Some"))],
          None,
        ),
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
      let ty = Label(LabelName.of_literal("a")) |> SyntaxTerm.Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Label as type",
        ([], Some(Message.Type(computed(ty)))),
        status,
      );
    },
  ),
  test_case(
    "Label under ConstructorExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label(LabelName.of_literal("a")) |> SyntaxTerm.Typ.temp;
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TypVar.of_literal("Option")),
        );
      let status =
        DeriveTypStatus.derive(ctx, ConstructorExpected(Unique, sum_ty), ty);
      check(
        typ_status_testable,
        "Label where constructor expected",
        ([Mark.TypWantConstructorFoundType(computed(ty))], None),
        status,
      );
    },
  ),
  test_case(
    "Label under VariantExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label(LabelName.of_literal("a")) |> SyntaxTerm.Typ.temp;
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TypVar.of_literal("Option")),
        );
      let status =
        DeriveTypStatus.derive(ctx, VariantExpected(Unique, sum_ty), ty);
      check(
        typ_status_testable,
        "Label where variant expected",
        ([Mark.TypWantConstructorFoundType(computed(ty))], None),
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
      let ty = Atom(Int) |> SyntaxTerm.Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Atom type ok",
        ([], Some(Message.Type(computed(ty)))),
        status,
      );
    },
  ),
  test_case(
    "Other type under ConstructorExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Atom(Int) |> SyntaxTerm.Typ.temp;
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TypVar.of_literal("Option")),
        );
      let status =
        DeriveTypStatus.derive(ctx, ConstructorExpected(Unique, sum_ty), ty);
      check(
        typ_status_testable,
        "Constructor expected elsewhere",
        ([Mark.TypWantConstructorFoundType(computed(ty))], None),
        status,
      );
    },
  ),
];

let warned = item => Some(Warnings([item]));
let mismatch = (~ana_written=?, ana, syn) =>
  Some(
    Marks([
      ExpectationMismatch({
        ana,
        ana_written,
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
          Typ.(
            poly(
              TPat.var(TypVar.of_literal("a")),
              arrow(unknown(Internal), var(TypVar.of_literal("a"))),
            )
          )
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
            FIError.TPat.var(
              ~ann=warned(TPat(NonContractive(TypVar.of_literal("y")))),
              TypVar.of_literal("y"),
            ),
            FIError.Typ.var(TypVar.of_literal("y")),
            ty_alias(
              FIError.TPat.empty_hole(),
              FIError.Typ.var(TypVar.of_literal("y")),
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
        let t = FTemp.Typ.var(TypVar.of_literal("T"));
        let loop =
          FTemp.Typ.(
            rec_(
              FTemp.TPat.var(TypVar.of_literal("T")),
              var(TypVar.of_literal("T")),
            )
          );
        annotated_tree_test(
          ~source=
            "type T = T in let a : T = 1 in let b : T = [1] in let c : T = fun (x : Int) -> x in (a, b, c)",
          "Marks and warnings",
          FTemp.Typ.(prod([loop, loop, loop])),
          FIError.Exp.(
            ty_alias(
              FIError.TPat.var(
                ~ann=warned(TPat(NonContractive(TypVar.of_literal("T")))),
                TypVar.of_literal("T"),
              ),
              FIError.Typ.var(TypVar.of_literal("T")),
              let_(
                FIError.Pat.(
                  asc(
                    var(WrittenVar.of_literal("a")),
                    FIError.Typ.var(TypVar.of_literal("T")),
                  )
                ),
                int(
                  ~ann=mismatch(computed(t), computed(FTemp.Typ.int())),
                  1,
                ),
                let_(
                  FIError.Pat.(
                    asc(
                      var(WrittenVar.of_literal("b")),
                      FIError.Typ.var(TypVar.of_literal("T")),
                    )
                  ),
                  list_lit(
                    ~ann=
                      mismatch(
                        computed(t),
                        computed(FTemp.Typ.(list(int()))),
                      ),
                    [int(1)],
                  ),
                  let_(
                    FIError.Pat.(
                      asc(
                        var(WrittenVar.of_literal("c")),
                        FIError.Typ.var(TypVar.of_literal("T")),
                      )
                    ),
                    fun_(
                      ~ann=
                        mismatch(
                          computed(t),
                          computed(FTemp.Typ.(arrow(int(), int()))),
                        ),
                      FIError.Pat.(
                        parens(
                          asc(
                            var(WrittenVar.of_literal("x")),
                            FIError.Typ.int(),
                          ),
                        )
                      ),
                      var(WrittenVar.of_literal("x")),
                      (),
                      (),
                    ),
                    parens(
                      tuple([
                        var(WrittenVar.of_literal("a")),
                        var(WrittenVar.of_literal("b")),
                        var(WrittenVar.of_literal("c")),
                      ]),
                    ),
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
        let loop =
          FTemp.Typ.(
            rec_(
              FTemp.TPat.var(TypVar.of_literal("T")),
              var(TypVar.of_literal("T")),
            )
          );
        annotated_tree_test(
          ~source="type T = T in fun (x : T) -> ((x : T), (? : T))",
          "Marks and warnings",
          FTemp.Typ.(arrow(loop, prod([loop, loop]))),
          FIError.Exp.(
            ty_alias(
              FIError.TPat.var(
                ~ann=warned(TPat(NonContractive(TypVar.of_literal("T")))),
                TypVar.of_literal("T"),
              ),
              FIError.Typ.var(TypVar.of_literal("T")),
              fun_(
                FIError.Pat.(
                  parens(
                    asc(
                      var(WrittenVar.of_literal("x")),
                      FIError.Typ.var(TypVar.of_literal("T")),
                    ),
                  )
                ),
                parens(
                  tuple([
                    parens(
                      asc(
                        var(WrittenVar.of_literal("x")),
                        FIError.Typ.var(TypVar.of_literal("T")),
                      ),
                    ),
                    parens(
                      asc(
                        empty_hole(),
                        FIError.Typ.var(TypVar.of_literal("T")),
                      ),
                    ),
                  ]),
                ),
                (),
                (),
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
                FTemp.TPat.var(TypVar.of_literal("x")),
                rec_(
                  FTemp.TPat.var(TypVar.of_literal("y")),
                  var(TypVar.of_literal("x")),
                ),
              )
            );
          let mismatch =
            Marks([
              ExpectationMismatch({
                ana: computed(rec_type),
                ana_written: None,
                syn: computed(FTemp.Typ.prod([])),
              }),
            ]);
          annotated_tree_test(
            "fun (() : rec x -> rec y -> x) -> []",
            FTemp.Typ.(arrow(rec_type, list(unknown(Internal)))),
            FIError.Exp.(
              fun_(
                FIError.Pat.(
                  asc(
                    tuple(~ann=Some(mismatch), []),
                    FIError.Typ.(
                      rec_(
                        ~ann=
                          warned(
                            Typ(NonContractive(TypVar.of_literal("x"))),
                          ),
                        FIError.TPat.var(TypVar.of_literal("x")),
                        rec_(
                          FIError.TPat.var(TypVar.of_literal("y")),
                          var(TypVar.of_literal("x")),
                        ),
                      )
                    ),
                  )
                ),
                list_lit([]),
                (),
                (),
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
                FTemp.TPat.var(TypVar.of_literal("x")),
                rec_(FTemp.TPat.empty_hole(), var(TypVar.of_literal("x"))),
              )
            );
          let mismatch =
            Marks([
              ExpectationMismatch({
                ana: computed(rec_type),
                ana_written: None,
                syn: computed(FTemp.Typ.prod([])),
              }),
            ]);
          annotated_tree_test(
            "fun (() : rec x -> rec ? -> x) -> 132032.832758",
            FTemp.Typ.(arrow(rec_type, float())),
            FIError.Exp.(
              fun_(
                FIError.Pat.(
                  asc(
                    tuple(~ann=Some(mismatch), []),
                    FIError.Typ.(
                      rec_(
                        ~ann=
                          warned(
                            Typ(NonContractive(TypVar.of_literal("x"))),
                          ),
                        FIError.TPat.var(TypVar.of_literal("x")),
                        rec_(
                          FIError.TPat.empty_hole(),
                          var(TypVar.of_literal("x")),
                        ),
                      )
                    ),
                  )
                ),
                float(132032.832758),
                (),
                (),
              )
            ),
          );
        },
      ),
    skip_known_bug(
      "all_ctrs_of_type called with a non-normalized type", // https://github.com/hazelgrove/hazel/issues/1626
      {|fun (?: (Float((+ A(Bool))))) -> ""|},
    ),
    // These overflowed Ty.normalize and raised Not_found respectively, so
    // reaching a type at all is the regression being pinned.
    synthesizes(
      "self-referential type alias in a pattern annotation (#1623)",
      {|type y = y -> ? in fun (A: (y)) -> a|},
      Some(
        FTemp.Typ.(
          arrow(
            rec_(
              FTemp.TPat.var(TypVar.of_literal("y")),
              arrow(
                var(TypVar.of_literal("y")),
                unknown(Hole(EmptyHole)),
              ),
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
      Some(
        FTemp.(
          Typ.(
            rec_(
              TPat.var(TypVar.of_literal("T")),
              arrow(int(), var(TypVar.of_literal("T"))),
            )
          )
        ),
      ),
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
        let loop =
          FTemp.Typ.(
            rec_(
              FTemp.TPat.var(TypVar.of_literal("x")),
              var(TypVar.of_literal("x")),
            )
          );
        annotated_tree_test(
          ~source="fun (y : rec x -> x) -> (y : Int)",
          "Marks and warnings",
          FTemp.Typ.(arrow(loop, int())),
          FIError.Exp.(
            fun_(
              FIError.Pat.(
                parens(
                  asc(
                    var(WrittenVar.of_literal("y")),
                    FIError.Typ.(
                      rec_(
                        ~ann=
                          warned(
                            Typ(NonContractive(TypVar.of_literal("x"))),
                          ),
                        FIError.TPat.var(TypVar.of_literal("x")),
                        var(TypVar.of_literal("x")),
                      )
                    ),
                  ),
                )
              ),
              parens(
                asc(
                  var(
                    ~ann=
                      mismatch(
                        ~ana_written=FTemp.Typ.int(),
                        computed(FTemp.Typ.int()),
                        computed(loop),
                      ),
                    WrittenVar.of_literal("y"),
                  ),
                  FIError.Typ.int(),
                ),
              ),
              (),
              (),
            )
          ),
        );
      },
    ),
    test_case(
      "A self-loop in parentheses is warned and does not loop",
      `Quick,
      () => {
        let loop =
          FTemp.Typ.(
            rec_(
              FTemp.TPat.var(TypVar.of_literal("x")),
              parens(var(TypVar.of_literal("x"))),
            )
          );
        annotated_tree_test(
          ~source="fun (y : rec x -> (x)) -> (y : Int)",
          "Marks and warnings",
          FTemp.Typ.(arrow(loop, int())),
          FIError.Exp.(
            fun_(
              FIError.Pat.(
                parens(
                  asc(
                    var(WrittenVar.of_literal("y")),
                    FIError.Typ.(
                      rec_(
                        ~ann=
                          warned(
                            Typ(NonContractive(TypVar.of_literal("x"))),
                          ),
                        FIError.TPat.var(TypVar.of_literal("x")),
                        parens(var(TypVar.of_literal("x"))),
                      )
                    ),
                  ),
                )
              ),
              parens(
                asc(
                  var(
                    ~ann=
                      mismatch(
                        ~ana_written=FTemp.Typ.int(),
                        computed(FTemp.Typ.int()),
                        computed(loop),
                      ),
                    WrittenVar.of_literal("y"),
                  ),
                  FIError.Typ.int(),
                ),
              ),
              (),
              (),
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
            rec_(
              FTemp.TPat.var(TypVar.of_literal("x")),
              rec_(
                FTemp.TPat.var(TypVar.of_literal("y")),
                var(TypVar.of_literal("x")),
              ),
            )
          );
        annotated_tree_test(
          ~source="fun (f : rec x -> rec y -> x) -> f",
          "Marks and warnings",
          FTemp.Typ.arrow(ty, ty),
          FIError.Exp.(
            fun_(
              FIError.Pat.(
                parens(
                  asc(
                    var(WrittenVar.of_literal("f")),
                    FIError.Typ.(
                      rec_(
                        ~ann=
                          warned(
                            Typ(NonContractive(TypVar.of_literal("x"))),
                          ),
                        FIError.TPat.var(TypVar.of_literal("x")),
                        rec_(
                          FIError.TPat.var(TypVar.of_literal("y")),
                          var(TypVar.of_literal("x")),
                        ),
                      )
                    ),
                  ),
                )
              ),
              var(WrittenVar.of_literal("f")),
              (),
              (),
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
            rec_(
              FTemp.TPat.var(TypVar.of_literal("x")),
              rec_(
                FTemp.TPat.var(TypVar.of_literal("y")),
                var(TypVar.of_literal("y")),
              ),
            )
          );
        annotated_tree_test(
          ~source="fun (f : rec x -> rec y -> y) -> f",
          "Marks and warnings",
          FTemp.Typ.arrow(ty, ty),
          FIError.Exp.(
            fun_(
              FIError.Pat.(
                parens(
                  asc(
                    var(WrittenVar.of_literal("f")),
                    FIError.Typ.(
                      rec_(
                        FIError.TPat.var(TypVar.of_literal("x")),
                        rec_(
                          ~ann=
                            warned(
                              Typ(NonContractive(TypVar.of_literal("y"))),
                            ),
                          FIError.TPat.var(TypVar.of_literal("y")),
                          var(TypVar.of_literal("y")),
                        ),
                      )
                    ),
                  ),
                )
              ),
              var(WrittenVar.of_literal("f")),
              (),
              (),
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
            rec_(
              FTemp.TPat.var(TypVar.of_literal("x")),
              rec_(
                FTemp.TPat.var(TypVar.of_literal("x")),
                var(TypVar.of_literal("x")),
              ),
            )
          );
        annotated_tree_test(
          ~source="fun (f : rec x -> rec x -> x) -> f",
          "Marks and warnings",
          FTemp.Typ.arrow(ty, ty),
          FIError.Exp.(
            fun_(
              FIError.Pat.(
                parens(
                  asc(
                    var(WrittenVar.of_literal("f")),
                    FIError.Typ.(
                      rec_(
                        FIError.TPat.var(TypVar.of_literal("x")),
                        rec_(
                          ~ann=
                            warned(
                              Typ(NonContractive(TypVar.of_literal("x"))),
                            ),
                          FIError.TPat.var(TypVar.of_literal("x")),
                          var(TypVar.of_literal("x")),
                        ),
                      )
                    ),
                  ),
                )
              ),
              var(WrittenVar.of_literal("f")),
              (),
              (),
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
