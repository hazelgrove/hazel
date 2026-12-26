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
    let (info: Info.typ, _) =
      Statics.utyp_to_info_map(
        ~ctx,
        ~expects,
        ~ancestors=[],
        ty,
        Statics.Map.empty,
      );
    let ok =
      switch (info.message) {
      | Some(Message.TypOk(ok)) => Some(ok)
      | _ => None
      };
    (info.marks, ok);
  };
};

let typ_status_testable =
  testable(
    Fmt.using(DeriveTypStatus.show_typ_status, Fmt.string),
    DeriveTypStatus.equal_typ_status,
  );

/* Chains of negations: the kind of each, outermost first, and the number of
   static errors. */
module NegationChains = {
  let check_statics = (src: string): (list(Operators.op_un), int) => {
    let (m, elab) =
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Int)),
        AtOnce.exp(src),
      );
    let kinds = ref([]);
    let _ =
      Exp.map_term(
        ~f_exp=
          (cont, e) => {
            switch (e.term) {
            | UnOp(op, _) => kinds := [op, ...kinds^]
            /* only negations are collected */
            | _ => ()
            };
            cont(e);
          },
        elab,
      );
    (List.rev(kinds^), List.length(Statics.Map.error_ids(m)));
  };

  let int: Operators.op_un = Int(Minus);
  let nat: Operators.op_un = Nat(Minus);
  let sint: Operators.op_un = SInt(Minus);
  let float: Operators.op_un = Float(Minus);
  let not: Operators.op_un = Bool(Not);

  let short = [
    ("- - 1.5", [float, float], 0),
    ("- (- (- 1.5))", [float, float, float], 0),
    ("- ^^fold(- 1.5)", [float, float], 0),
    ("if - - 1.5 then 1 else 2", [float, float], 1),
    ("if ! - ! - 1.5 then 1 else 2", [not, int, not, float], 3),
    ("- - ! true", [int, int, not], 1),
    ("let x : SInt = 1 in - - x", [sint, sint], 0),
    /* These operands don't decide, so the use mode does. */
    ("- - ?", [int, int], 0),
    ("let x : Nat = 1 in - - x", [int, int], 1),
    ("use Nat in - - 1", [nat, nat], 2),
    /* An ascription's class is its annotation's, not its body's. */
    ("- - (1 : Float)", [float, float], 0),
    ("- - (1.5 : ?)", [int, int], 0),
    ("- (- 1 : Float)", [float, float], 0),
    /* A literal's class is the one it has under the use mode. */
    ("use Float in - - 5", [float, float], 0),
    ("use Float in - - (3 : Int)", [int, int], 0),
    ("- - (use Float in 5)", [float, float], 0),
    /* An Int and a Float disagree, so neither decides. */
    ("- (if false then 1.5 else - 5)", [int, int], 1),
    /* In Nat there is no `- 5`, so 1.5 decides, and the other branch is
       told. */
    ("use Nat in - (if false then 1.5 else - 5)", [float, float], 0),
    ("- (if false then 1.5 else (fix x -> 5))", [float], 0),
  ];

  /* Deep enough to take hours if any level doubled the work. */
  let depth = 24;
  let chain = (negation: string): string =>
    String.concat(List.init(depth, ~f=_ => negation));
  let closed = chain;

  let deep = [
    (
      "if " ++ chain("! - ") ++ "1.5 then 1 else 2",
      List.concat(
        List.init(depth, ~f=i => [not, i == depth - 1 ? float : int]),
      ),
      2 * depth - 1,
    ),
    (
      "use Nat in " ++ chain("- ") ++ "1",
      List.init(depth, ~f=_ => nat),
      depth,
    ),
    (chain("- ") ++ "1.5", List.init(depth, ~f=_ => float), 0),
    (
      chain("- (case ") ++ "1.5" ++ closed(" | x => x end)"),
      List.init(depth, ~f=_ => float),
      0,
    ),
    (
      chain("- (let x = ") ++ "1.5" ++ closed(" in x)"),
      List.init(depth, ~f=_ => float),
      0,
    ),
    (
      chain("- (if true then ") ++ "1.5" ++ closed(" else 2.)"),
      List.init(depth, ~f=_ => float),
      0,
    ),
    (
      chain("- (true && ") ++ "true" ++ closed(")"),
      List.init(depth, ~f=_ => int),
      2 * depth - 1,
    ),
    (
      chain("- (\"a\" ++ ") ++ "\"a\"" ++ closed(")"),
      List.init(depth, ~f=_ => int),
      2 * depth - 1,
    ),
    (
      chain("- (") ++ "1.5" ++ closed(" : ?)"),
      List.init(depth, ~f=_ => int),
      0,
    ),
    (
      "fun f -> " ++ chain("- f(") ++ "1.5" ++ closed(")"),
      List.init(depth, ~f=_ => int),
      0,
    ),
    (
      chain("- (let x = ") ++ "true" ++ closed(" in x && true)"),
      List.init(depth, ~f=_ => int),
      2 * depth - 1,
    ),
    (
      chain("- (case ") ++ "true" ++ closed(" | x => x && true end)"),
      List.init(depth, ~f=_ => int),
      2 * depth - 1,
    ),
  ];

  let check_all = programs =>
    List.iter(programs, ~f=((src, kinds, errors)) =>
      check(
        pair(
          list(testable(Operators.pp_op_un, Operators.equal_op_un)),
          Alcotest.int,
        ),
        src,
        (kinds, errors),
        check_statics(src),
      )
    );

  let tests = [
    test_case(
      "A chain of negations is decided by its last operand", `Quick, () =>
      check_all(short)
    ),
    test_case("A deep chain of negations checks in seconds", `Quick, () =>
      check_all(deep)
    ),
    test_case(
      "What is within a negation is recorded as checked at its kind",
      `Quick,
      () =>
      List.iter(
        [
          "use Nat in - (if false then 1.5 else - 5)",
          "- (if false then 1.5 else (fix x -> 5))",
        ],
        ~f=src => {
          let map = statics(AtOnce.exp(src));
          let five =
            info_where(
              map,
              fun
              | (Atom(Int(n)): Exp.term) =>
                Bigint.equal(n, Bigint.of_int(5))
              /* only the literal is looked for */
              | _ => false,
            );
          check(
            pair(testable_typ, testable_typ),
            src,
            FTemp.Typ.(float(), float()),
            (five.ana, five.elab_syn_ty),
          );
        },
      )
    ),
  ];
};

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
        Ctx.extend_alias(
          ctx0,
          TyVar.of_written("A"),
          Id.invalid,
          Atom(Int) |> Typ.temp,
        );
      let ty = Var(TyVar.of_written("A")) |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Alias is a type",
        (
          [],
          Some(
            Message.TypeAlias(
              TyVar.of_written("A"),
              Typ.weak_head_normalize(ctx, ty),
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
      let ty = Var(TyVar.of_written("X")) |> Typ.temp;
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
            name: TyVar.of_written("T"),
            in_term: TyVar.of_written("T"),
            id: Id.invalid,
            kind: Abstract,
            typ_kind: TypKind.Type,
          },
        );
      let ty = Var(TyVar.of_written("T")) |> Typ.temp;
      let status = DeriveTypStatus.derive(ctx, TypeExpected, ty);
      check(
        typ_status_testable,
        "Abstract type variable",
        ([], Some(Message.Type(Var(TyVar.of_written("T")) |> Typ.temp))),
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
          Ctx.lookup_alias(ctx, TyVar.at("Option", Builtin)),
        );
      let ty = Var(TyVar.of_written("Some")) |> Typ.temp;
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
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TyVar.at("Option", Builtin)),
        );
      let ty = Var(TyVar.of_written("Some")) |> Typ.temp;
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
    "Label under ConstructorExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Label("a") |> Typ.temp;
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TyVar.at("Option", Builtin)),
        );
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
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TyVar.at("Option", Builtin)),
        );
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
    "Other type under ConstructorExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let ty = Atom(Int) |> Typ.temp;
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TyVar.at("Option", Builtin)),
        );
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
  test_case(
    "Parens and Projector under VariantExpected/ConstructorExpected => WantConstructorFoundType",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let sum_ty =
        Option.value_exn(
          Ctx.lookup_alias(ctx, TyVar.at("Option", Builtin)),
        );
      let fold_data: Grammar.projector_data = {
        kind: ProjectorKind.Fold,
        model: "",
      };
      let inner = Var(TyVar.of_written("Some")) |> Typ.temp;
      let parens_ty = Parens(inner) |> Typ.temp;
      let proj_ty = Projector(fold_data, inner) |> Typ.temp;
      check(
        typ_status_testable,
        "Parens(Var) under VariantExpected",
        ([Mark.TypWantConstructorFoundType(parens_ty)], None),
        DeriveTypStatus.derive(
          ctx,
          VariantExpected(Unique, sum_ty),
          parens_ty,
        ),
      );
      check(
        typ_status_testable,
        "Parens(Var) under ConstructorExpected",
        ([Mark.TypWantConstructorFoundType(parens_ty)], None),
        DeriveTypStatus.derive(
          ctx,
          ConstructorExpected(Unique, sum_ty),
          parens_ty,
        ),
      );
      check(
        typ_status_testable,
        "Projector(Var) under VariantExpected",
        ([Mark.TypWantConstructorFoundType(proj_ty)], None),
        DeriveTypStatus.derive(
          ctx,
          VariantExpected(Unique, sum_ty),
          proj_ty,
        ),
      );
      check(
        typ_status_testable,
        "Projector(Var) under ConstructorExpected",
        ([Mark.TypWantConstructorFoundType(proj_ty)], None),
        DeriveTypStatus.derive(
          ctx,
          ConstructorExpected(Unique, sum_ty),
          proj_ty,
        ),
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
        written_size: None,
      }),
    ]),
  );

/* The Info of every use of the variable [var] in [map]. */
let uses_of = (map: Statics.Map.t, var: string): list(Info.exp) => {
  let use = Exp.fresh(Var(var));
  Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoExp(info) when Equality.syntactic.exp(info.user_term, use) => [
        info,
        ...acc,
      ]
    | InfoExp(_)
    | InfoDrv(_)
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => acc
    }
  );
};

/* [var] is used once, with a type written as the alias `T`, which in the
   use's context stands for [expected]. */
let check_alias_at_use = (map: Statics.Map.t, var: string, expected: Typ.t) => {
  let uses = uses_of(map, var);
  check(int, "number of uses of " ++ var, 1, List.length(uses));
  let info = List.hd_exn(uses);
  let ty = info.elab_syn_ty;
  /* No variable here means the alias was already expanded. */
  check(
    option(string),
    var ++ ": alias as written in " ++ Typ.show(ty),
    Some("T"),
    Option.map(~f=TyVar.written, Typ.var_of(ty)),
  );
  check(
    testable_typ,
    var ++ ": alias meaning at the use",
    expected,
    Typ.normalize(info.ctx, ty),
  );
};

let tests = (
  "Statics.Types",
  [
    /* Two aliases of one name are two (Typ.bind_tvar), so
       the alias in a variable's type keeps the meaning it had at the binder,
       while references after the second alias get the new meaning. */
    test_case(
      "a shadowed alias keeps its meaning",
      `Quick,
      () => {
        let map =
          statics(
            parse_exp(
              {|type T = Int in
let x : T = 1 in
type T = Bool in
let y : T = true in
(x, y)|},
            ),
          );
        check_alias_at_use(map, "x", FTemp.Typ.int());
        check_alias_at_use(map, "y", FTemp.Typ.bool());
      },
    ),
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
    fully_consistent_typecheck(
      "A type alias shadowed later keeps its meaning in earlier annotations",
      {|type T = Int in let x : T = 1 in type T = Bool in x + 1|},
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "A type alias shadowed by a type function's variable keeps its meaning",
      {|type X = Int in let a : X = 1 in (typfun X -> a + 1)@<Bool>|},
      Some(FTemp.Typ.int()),
    ),
    /* A later alias of the same name must not capture references made by
       earlier aliases: `Skel` means the first `T` (as in OCaml, cf.
       haz3lcore's Skel.Stacks), so resolving the second `T` terminates. */
    fully_consistent_typecheck(
      "shadowing alias does not capture an earlier alias's reference",
      {|type T = + A + B(T) in
type Skel = T in
type T = (output=[Skel]) in
let x : T = (output=[B(A)]) in
1|},
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "the same shadowing inside a module (haz3lcore's Skel.Stacks)",
      {|type T = + A + B(T) in
module Stacks = {
  type Skel = T;
  type T = (output=[Skel]);
  let x : T = (output=[B(A)])
} in
let y : Stacks.T = (output=[A]) in
1|},
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "shadowed alias resolves to the binding in scope at its definition",
      {|type S = Int in
type T = (a=S) in
type S = Bool in
let x : T = (a=1) in
x.a + 1|},
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "alias cycle through shadowing terminates",
      {|type A = Int in
type B = A in
type A = B in
let x : A = 1 in
let y : B = x in
y + 1|},
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "alias shadowing a type parameter terminates",
      {|typfun T -> fun (t : T) ->
  type B = T in
  type T = B in
  let u : T = t in
  u|},
      Some(FTemp.(Typ.(poly(TPat.var("T"), arrow(var("T"), var("T")))))),
    ),
    synthesizes(
      "alias captured by a later binding of a name it used while unbound",
      {|type B = A in
type A = B in
let x : A = 1 in
1|},
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "shadowed alias keeps its meaning in an earlier variable's annotation",
      {|type T = Int in let x : T = 1 in type T = Bool in x + 1|},
      Some(FTemp.Typ.int()),
    ),
    /* https://github.com/hazelgrove/hazel/issues/2478 */
    reports_errors(
      1,
      "an annotation is checked against the alias it named, not a later one",
      {|type T = Int in let x : T = 1 in type T = Bool in !x|},
    ),
    /* A type name unbound where it is written is the unknown type, so a
       later binding of the name does not capture it. */
    reports_errors(
      1,
      "an unbound name in an annotation is not captured by the first later alias",
      {|let f = fun (x : T) -> x in type T = Int in type T = Bool in f(true)|},
    ),
    reports_errors(
      1,
      "an unbound name in an annotation is not captured by the alias in scope at its use",
      {|let f = fun (x : T) -> x in type T = Int in type T = Bool in f(1)|},
    ),
    reports_errors(
      1,
      "an unbound name in an expected type is not captured by an alias in its scope",
      {|((type T = Bool in 1) : T)|},
    ),
    reports_errors(
      2,
      "an unbound name in an annotation is not captured by a later type function variable",
      {|let f : T -> T = fun x -> x in typfun T -> typfun T -> (f : T -> T)|},
    ),
    reports_errors(
      1,
      "an unbound name in a constructor's type is not captured by a later alias",
      {|type S = + A(T) in type T = Int in type T = Bool in A(true)|},
    ),
    /* A value of the name roots paths (`x.T`) but is not a type, so the
       name is unbound as a type, and its type leaves the value's scope. */
    reports_errors(
      1,
      "a type named as only a value is not captured by a later alias",
      {|(let x : Int = 1 in fun (y : x) -> 1)(type x = Int in true)|},
    ),
    /* #2956: `let x = y` binds a value, not a type alias of `y`'s. */
    reports_errors(
      1,
      "a let of a variable does not make a type alias of the variable's name",
      {|let y = 1 in type y = Bool in let x = y in (true : x)|},
    ),
    fully_consistent_typecheck(
      "a renamed type binder does not take a name written in its scope",
      {|type a = Int in type a = Bool in type a' = String in (true : a)|},
      Some(FTemp.Typ.bool()),
    ),
    fully_consistent_typecheck(
      "type function variable shadowing an alias keeps an earlier annotation",
      {|type X = Int in let a : X = 1 in (typfun X -> a + 1)@<Bool>|},
      Some(FTemp.Typ.int()),
    ),
    /* Two type binders of one name are two (Typ.bind_tvar), so the values of
       the later T and the earlier T's do not mix. */
    reports_errors(
      1,
      "a shadowed type function variable still types its earlier variables",
      {|typfun T -> fun (t : T) -> typfun T -> t + 1|},
    ),
    reports_errors(
      1,
      "branches of a shadowed and a shadowing type variable differ",
      {|typfun T -> fun (t : T) -> typfun T -> fun (u : T) -> if true then t else u|},
    ),
    reports_errors(
      1,
      "an annotation names the shadowing type variable, not the shadowed one",
      {|typfun T -> fun (t : T) -> typfun T -> fun (u : T) -> (t : T)|},
    ),
    reports_errors(
      1,
      "an alias under a poly binder shadowing its name in an annotation keeps its meaning",
      {|typfun T -> type X = T in fun (g : poly T -> T) -> (g : poly T -> X)|},
    ),
    /* Dev reports nothing and runs to the stuck `true + 1`. */
    reports_errors(
      1,
      "an alias under a poly binder shadowing a plain alias's name in an annotation keeps its meaning",
      {|type T = Int in type X = T in
let id : poly T -> T -> T = typfun T -> fun x -> x in
let g : poly T -> T -> X = id in
g@<Bool>(true) + 1|},
    ),
    /* A binder inside a type is named apart from the context it is written
       in, so an alias bound later can share its name; the types below are
       compared where that alias is in scope. Dev reports nothing for the
       first two and runs the first to the stuck `true + 1`. */
    reports_errors(
      1,
      "an alias bound after a poly binder of its name keeps its meaning under that binder",
      {|let id : poly T -> T -> T = typfun T -> fun x -> x in
type T = Int in type X = T in
(id : poly T -> T -> X)@<Bool>(true) + 1|},
    ),
    reports_errors(
      1,
      "a type function variable bound after a poly binder of its name keeps its meaning under that binder",
      {|type T = Int in
let id : poly T -> T -> T = typfun T -> fun x -> x in
typfun T -> type X = T in (id : poly T -> T -> X)|},
    ),
    reports_errors(
      1,
      "an alias bound after a rec binder of its name keeps its meaning under that binder",
      {|fun (f : (rec T -> (T, T)) -> Int) ->
type T = Int in type X = T in (f : (rec T -> (X, T)) -> Int)|},
    ),
    reports_errors(
      0,
      "an alias bound after a rec binder of its name is still its definition under that binder",
      {|fun (f : (rec T -> (Int, T)) -> Int) ->
type T = Int in type X = T in (f : (rec T -> (X, T)) -> Int)|},
    ),
    reports_errors(
      1,
      "an alias bound after a poly binder of its name keeps its meaning under that binder in a list",
      {|fun (f : [poly T -> T]) -> typfun T -> type X = T in (f : [poly T -> X])|},
    ),
    reports_errors(
      1,
      "a type function returning the shadowed variable returns it whatever it is applied to",
      {|typfun T -> fun (t : T) -> (typfun T -> t)@<Int> + 1|},
    ),
    reports_errors(
      1,
      "a type function returning the shadowed variable is not polymorphic in its own",
      {|typfun T -> fun (t : T) -> let g = typfun T -> t in (g : poly U -> U)|},
    ),
    reports_errors(
      1,
      "an alias shadowing a type function variable keeps its earlier variables' type",
      {|typfun T -> fun (t : T) -> type T = Int in t + 1|},
    ),
    fully_consistent_typecheck(
      "the expected type of a type function body keeps the enclosing type variable",
      {|typfun T -> fun (t : T) -> ((typfun T -> t) : poly U -> T)|},
      Some(
        FTemp.Typ.(
          poly(
            FTemp.TPat.var("T"),
            arrow(var("T"), poly(FTemp.TPat.var("U"), var("T"))),
          )
        ),
      ),
    ),
    synthesizes(
      "a type function variable reusing a name in scope is numbered",
      {|typfun T -> fun (t : T) -> typfun T -> t|},
      Some(
        FTemp.Typ.(
          poly(
            FTemp.TPat.var("T"),
            arrow(
              var("T"),
              poly(
                Language.TPat.rename(
                  TyVar_Util.renamed("T", 1),
                  FTemp.TPat.var("T"),
                ),
                var("T"),
              ),
            ),
          )
        ),
      ),
    ),
    fully_consistent_typecheck(
      "a type function shadowing its enclosing variable is a renaming of one that does not",
      {|(typfun T -> fun (t : T) -> typfun T -> t) : poly A -> A -> poly B -> A|},
      Some(
        FTemp.Typ.(
          poly(
            FTemp.TPat.var("A"),
            arrow(var("A"), poly(FTemp.TPat.var("B"), var("A"))),
          )
        ),
      ),
    ),
    fully_consistent_typecheck(
      "an alias body is analyzed against the enclosing alias of the same name",
      {|type T = Int in ((type T = Bool in 1) : T)|},
      Some(FTemp.Typ.int()),
    ),
    fully_consistent_typecheck(
      "an alias body is analyzed against the enclosing type variable of the same name",
      {|typfun T -> fun (t : T) -> ((type T = Int in t) : T)|},
      Some(
        FTemp.Typ.(poly(FTemp.TPat.var("T"), arrow(var("T"), var("T")))),
      ),
    ),
    fully_consistent_typecheck(
      "a recursive alias reusing a name in scope is numbered throughout",
      {|typfun T -> fun (t : T) -> type T = Int -> T in fun (g : T) -> (g, t)|},
      Some(
        FTemp.Typ.(
          let t1 = TyVar_Util.renamed("T", 1);
          let local =
            rec_(
              Language.TPat.rename(t1, FTemp.TPat.var("T")),
              arrow(int(), Language.Typ.temp(Var(t1))),
            );
          poly(
            FTemp.TPat.var("T"),
            arrow(var("T"), arrow(local, prod([local, var("T")]))),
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
                    ~ty=FIError.Typ.unknown(SynSwitch),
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
    // https://github.com/hazelgrove/hazel/issues/2570
    test_case(
      "an alias that reaches itself through another alias terminates",
      `Quick,
      () =>
      ignore(statics(parse_exp("type y = x in type x = y in (1 : y)")))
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
                written_size: Some(0),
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
                list_lit(~ty=FIError.Typ.unknown(SynSwitch), []),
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
                written_size: Some(0),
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
    synthesizes(
      "a type applied to a sum in a pattern's ascription (#1626)",
      {|fun (?: (Float((+ A(Bool))))) -> ""|},
      Some(FTemp.Typ.(arrow(unknown(Internal), string()))),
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
      "fun (f : rec a -> (a, Int)) -> (f : rec b -> (Bool, Int))",
    ),
    inconsistent_typecheck(
      "A name free beside a hole binder is not the other type's bound variable",
      "type x = Int in fun (f : rec x -> (x, Int)) -> (f : rec ? -> (x, Int))",
    ),
    inconsistent_typecheck(
      "Renaming one recursive type's binder to the other's captures no free name",
      "type b = Int in fun (f : rec b -> (b, b)) -> (f : rec a -> (a, b))",
    ),
    inconsistent_typecheck(
      "Renaming one polymorphic type's binder to the other's captures no free name",
      "type b = Int in fun (f : poly b -> b) -> (f : poly a -> b)",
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
      "type T = Int -> T in fun (f : T) -> f(true)",
    ),
    fully_consistent_typecheck(
      "A constructor argument checks against a recursive alias through its unrolling",
      "type T = (T, Int) in type L = + C(T) in let v : L = C(?, 2) in 0",
      Some(FTemp.Typ.int()),
    ),
    /* Cell(T) and JS(T), builtin types with a parameter, invariant in it */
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
      "A step's result annotated JS(())",
      "let a = floats32(2) in let w : (Int, Float) -> JS(()) = fun (i, v) -> set(cell(a, i), v) in let m : JS(()) = bind(w(0, 1.), fun _ -> each(0, 2, fun i -> w(i, 2.))) in 1",
      Some(FTemp.Typ.int()),
    ),
    inconsistent_typecheck(
      "An Int is not an JS(Int)",
      parse_exp("let x : JS(Int) = 3 in x"),
    ),
    inconsistent_typecheck(
      "JS(Int) is not JS(Float)",
      parse_exp("let m : JS(Int) = pure(1) in let n : JS(Float) = m in 1"),
    ),
    inconsistent_typecheck(
      "A set answers (), not Int",
      parse_exp(
        "let a = floats32(1) in let m : JS(Int) = set(cell(a, 0), 1.) in 1",
      ),
    ),
    inconsistent_typecheck(
      "A Cell(Float) is not an JS(Float)",
      parse_exp(
        "let c : Cell(Float) = cell(floats32(1), 0) in let m : JS(Float) = c in 1",
      ),
    ),
    /* a record that can be written, Obj(T); a run with a scope, run_in : forall a -> (forall s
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
      "Type application kind failure",
      `Quick,
      () => {
        // This was https://github.com/hazelgrove/hazel/issues/1459 which used to crash statics.
        // With type-level application syntax, it is now a kind error rather than a parse failure.
        let exp = parse_exp("type x = Int(Float) in let y : x =  1");
        let s = statics(exp);
        let marks = errors(s) |> List.map(~f=snd) |> List.concat;

        check(
          bool,
          "Has kind error",
          true,
          List.exists(
            ~f=
              mark =>
                equal_mark(
                  mark,
                  Mark.TypParamApplyNonArrowKind(TypKind.Type),
                ),
            marks,
          ),
        );
      },
    ),
    /* A context that already has a use mode keeps it: the theorem list
       builds its context from the program's, which `use Float` sets. */
    test_case(
      "A stepper editor keeps the program's use mode",
      `Quick,
      () => {
        let ctx =
          SemanticCtx.of_ctx_and_env(
            Ctx.set_use_mode(Builtins.ctx_init(None), Some(Float)),
            Builtins.env_init,
          )
          |> SemanticCtx.ctx_for_new_term;
        check(
          bool,
          "use mode is Float",
          true,
          switch (ctx.use_mode) {
          | Some(Float) => true
          | Some(Int | Nat | SInt)
          | None => false
          },
        );
      },
    ),
    /* The expected class can't be a number's, so the operand decides: the
       one error is the condition's, not also one under the negation. */
    test_case(
      "A negated float where a Bool is expected is float negation",
      `Quick,
      () => {
        let (m, _) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp("if - 1.5 then 1 else 2"),
          );
        check(
          int,
          "static errors",
          1,
          List.length(Statics.Map.error_ids(m)),
        );
      },
    ),
    /* Boolean negation is never re-kinded, so checking it mustn't peek at
       its operand: each `!` would double the work. */
    test_case(
      "Nested boolean negation checks in linear time",
      `Quick,
      () => {
        let exp =
          parse_exp(
            "if "
            ++ String.concat(~sep="", List.init(24, ~f=_ => "! "))
            ++ "true then 1 else 2",
          );
        let (m, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        check(
          int,
          "static errors",
          0,
          List.length(Statics.Map.error_ids(m)),
        );
      },
    ),
  ]
  @ NegationChains.tests
  @ derive_typ_tests,
);
