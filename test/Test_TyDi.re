open Alcotest;
open Haz3lcore;
open Language;

/* Build a zipper with caret at the indicated position (¦),
 * compute statics, and return TyDi's suggestion buffer. */
let typed_with_ci = (code: string): (Zipper.t, option(Info.t)) => {
  let actions = Test_Editing.mk(code);
  let z = Test_Editing.perform(Zipper.init(), actions);
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  (z, Indicated.ci_for_completion(z, info_map));
};

let tydi_suggest = (code: string): option(string) => {
  open Util.OptUtil.Syntax;
  let (z, ci) = typed_with_ci(code);
  let* z = TyDi.set_buffer(~ci, z);
  TyDi.get_unparsed_buffer(z);
};

/* The text after accepting TyDi's suggestion */
let tydi_accept = (code: string): option(string) => {
  open Util.OptUtil.Syntax;
  let (z, ci) = typed_with_ci(code);
  let* z = TyDi.set_buffer(~ci, z);
  let+ z = Buffer.buffer_accept(~ci, z);
  Test_Editing.printer(z);
};

let tydi_accept_test = (~name, ~code, ~expect) =>
  test_case(name, `Quick, () =>
    check(option(string), name, expect, tydi_accept(code))
  );

let tydi_test = (~name, ~code, ~expect) =>
  test_case(name, `Quick, () =>
    check(option(string), name, expect, tydi_suggest(code))
  );

/* What xyz means by T is Bool, though T is redefined before the caret. */
let shadowed_alias_tests = {
  let test = (name, ~of_t, ~then_="let z : Int = xy¦", expect) =>
    test_case(
      name,
      `Quick,
      () => {
        let (xyz, xyw) = of_t;
        let (_, ci) =
          typed_with_ci(
            "let v = 1 in type T = Bool in "
            ++ xyz
            ++ " in type T = Int in "
            ++ xyw
            ++ " in "
            ++ then_,
          );
        let ci = Option.value_exn(ci);
        let offered =
          TyDiCtx.suggest_variable(ci)
          @ TyDiCtx.suggest_lookahead_variable(ci)
          |> List.map(~f=(s: TyDiSuggestion.t) => s.content);
        check(
          list(string),
          "offered of xyw and xyz",
          expect,
          List.filter(offered, ~f=String.is_prefix(~prefix="xy")),
        );
      },
    );
  let vars = ("let xyz : T = true", "let xyw : T = 1");
  let fields = (
    "let xyz : (a=T, b=T) = (a=true, b=true)",
    "let xyw : (a=T, b=T) = (a=1, b=1)",
  );
  [
    test("A variable", ~of_t=vars, ["xyw"]),
    test(
      "An application",
      ~of_t=(
        "let xyz : Int -> T = fun n -> true",
        "let xyw : Int -> T = fun n -> 1",
      ),
      ["xyw("],
    ),
    test("A member", ~of_t=fields, ["xyw.a", "xyw.b"]),
    test(
      "An application of a member",
      ~of_t=(
        "let xyz : (a=Int -> T, b=T) = (a=fun n -> true, b=true)",
        "let xyw : (a=Int -> T, b=Int) = (a=fun n -> 1, b=1)",
      ),
      ["xyw.b", "xyw.a("],
    ),
    test(
      "The first of a list",
      ~of_t=vars,
      ~then_="let z : [Int] = xy¦",
      ["xyw::"],
    ),
    test(
      "A variable used below its pattern",
      ~of_t=("let f = fun (b : T) -> b", "let g = fun (b : T) -> b"),
      ~then_="let (xy¦ : Int) = 1 in (f(xyz), g(xyw))",
      ["xyw"],
    ),
  ];
};

let dot_label_tests = (
  "TyDi.DotLabel",
  [
    tydi_test(
      ~name="Labeled tuple: prefix match",
      ~code="let m : (x=Int, length=Int) = (x=1, length=5) in m.le¦",
      ~expect=Some("ngth"),
    ),
    tydi_test(
      ~name="Labeled tuple: exact match, no suffix",
      ~code="let m : (x=Int, y=Int) = (x=1, y=2) in m.x¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Labeled tuple: second label",
      ~code="let m : (x=Int, year=Int) = (x=1, year=2) in m.ye¦",
      ~expect=Some("ar"),
    ),
    tydi_test(
      ~name="Labeled tuple: no match",
      ~code="let m : (x=Int, y=Int) = (x=1, y=2) in m.z¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Unknown type: no suggestions",
      ~code="m.x¦",
      ~expect=None,
    ),
    tydi_accept_test(
      ~name="Accept: a plain label extends the typed prefix",
      ~code="let m : (x=Int, length=Int) = (x=1, length=5) in m.le¦",
      ~expect=
        Some("let m : (x=Int, length=Int) = (x=1, length=5) in m.length¦"),
    ),
    tydi_accept_test(
      ~name="Accept: a label with a space is backticked",
      ~code="let m : (`ab cd`=Int) = (`ab cd`=1) in m.ab¦",
      ~expect=Some("let m : (`ab cd`=Int) = (`ab cd`=1) in m.`ab cd`¦"),
    ),
    tydi_accept_test(
      ~name="Accept: a keyword label is backticked",
      ~code="let m : (`let`=Int) = (`let`=1) in m.le¦",
      ~expect=Some("let m : (`let`=Int) = (`let`=1) in m.`let`¦"),
    ),
    tydi_test(
      ~name="Qualified field that needs backticks",
      ~code="let mm : (`a b`=String) = (`a b`=\"\") in let x : String = mm¦",
      ~expect=Some(".`a b`"),
    ),
    tydi_test(
      ~name="List dot projection: prefix match",
      ~code="let xs : [(name=String, age=Int)] = [] in xs.na¦",
      ~expect=Some("me"),
    ),
    tydi_test(
      ~name="Labeled tuple: 1-char dot label stays below min_prefix_len",
      ~code="let m : (length=Int) = (length=5) in m.l¦",
      ~expect=None,
    ),
  ],
);

let entry_label_tests = (
  "TyDi.EntryLabel",
  [
    tydi_test(
      ~name="First entry of an expected labeled tuple",
      ~code="let p : (width=Int, height=Int) = (wi¦",
      ~expect=Some("dth="),
    ),
    tydi_test(
      ~name="Unlabeled entry gets its inferred label over a builtin",
      ~code="let p : (width=Int, height=Int) = (width=1, he¦",
      ~expect=Some("ight="),
    ),
    tydi_test(
      ~name="Labeled argument",
      ~code="let f = fun (width=w, height=h) -> w in f(wi¦",
      ~expect=Some("dth="),
    ),
    tydi_test(
      ~name="Labeled tuple pattern",
      ~code="case (abc=1, d=2) | (ab¦",
      ~expect=Some("c="),
    ),
    tydi_test(
      ~name="A labeled entry's value is not offered a label",
      ~code="let p : (width=Int, height=Int) = (width=he¦",
      ~expect=Some("ad"),
    ),
    tydi_test(
      ~name="A fully typed label in a pattern is not offered its =",
      ~code="let (width¦, height) : (width=Int, height=Int) = (1, 2) in width",
      ~expect=None,
    ),
    tydi_test(
      ~name="A fully typed label in an expression is not offered its =",
      ~code="let p : (width=Int, height=Int) = (width¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="A label that needs backticks is not offered",
      ~code="let p : (`wi dth`=Int) = (wi¦",
      ~expect=None,
    ),
    tydi_accept_test(
      ~name="Accept: the label and = are inserted",
      ~code="let p : (width=Int, height=Int) = (width=1, he¦",
      ~expect=Some("let p : (width=Int, height=Int) = (width=1, height=¦?"),
    ),
  ],
);

let variable_tests = (
  "TyDi.Variables",
  [
    tydi_test(
      ~name="Complete variable prefix",
      ~code="let myvar = 5 in my¦",
      ~expect=Some("var"),
    ),
    tydi_test(
      ~name="Complete variable exact match",
      ~code="let x = 5 in x¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Multiple candidates: picks first alphabetically",
      ~code="let abc = 1 in let abd = 2 in ab¦",
      ~expect=Some("c"),
    ),
    /* When the top alphabetical match is exact, no suffix is returned,
     * even if longer matches exist. This is expected set_buffer behavior:
     * it tries only the first match. */
    tydi_test(
      ~name="Exact match at top suppresses longer matches",
      ~code="let x = 1 in let xy = 2 in x¦",
      ~expect=None,
    ),
    /* Builtins are included in suggestions */
    tydi_test(
      ~name="Builtin variable: string_of_int",
      ~code="let x : String = st¦",
      ~expect=Some("ring_capitalize("),
    ),
  ],
);

let constructor_tests = (
  "TyDi.Constructors",
  [
    tydi_test(
      ~name="Bool constructor: false",
      ~code="let x : Bool = fa¦",
      ~expect=Some("lse"),
    ),
    tydi_test(
      ~name="Sum type: None constructor",
      ~code="let x : +None +Some(Int) = No¦",
      ~expect=Some("ne"),
    ),
    tydi_test(
      ~name="Sum type: Some constructor application",
      ~code="let x : +None +Some(Int) = So¦",
      ~expect=Some("me("),
    ),
    tydi_test(
      ~name="Constructor in pattern",
      ~code="fun x : +None +Some(Int) -> case x | No¦",
      ~expect=Some("ne"),
    ),
    tydi_test(
      ~name="Constructor of a module's sum given a local name",
      ~code=
        "module M = { type T = +Apple +Pear(Int) } in type T = M.T in let x : T = App¦",
      ~expect=Some("le"),
    ),
  ],
);

let operand_tests = (
  "TyDi.Operands",
  [
    tydi_test(
      ~name="true for Bool",
      ~code="let x : Bool = tr¦",
      ~expect=Some("ue"),
    ),
    tydi_test(
      ~name="false for Bool",
      ~code="let x : Bool = fa¦",
      ~expect=Some("lse"),
    ),
    /* the derived Bool entry for "true" must suppress it when the
     * expected type is inconsistent */
    tydi_test(
      ~name="true not suggested for Int",
      ~code="let x : Int = tr¦",
      ~expect=None,
    ),
  ],
);

let leading_form_tests = (
  "TyDi.LeadingForms",
  [
    tydi_test(
      ~name="fun suggested for arrow type",
      ~code="let f : Int -> Int = fu¦",
      ~expect=Some("n "),
    ),
    tydi_test(
      ~name="test suggested for unit type",
      ~code="let t : () = te¦",
      ~expect=Some("st "),
    ),
    /* forall is a Bool-valued proposition (Statics.Forall) */
    tydi_test(
      ~name="forall suggested for Bool",
      ~code="let b : Bool = fora¦",
      ~expect=Some("ll "),
    ),
    tydi_test(
      ~name="forall not suggested for Int",
      ~code="let n : Int = fora¦",
      ~expect=None,
    ),
    /* of_* forms now carry DrvQuoteTy self types, so they are
     * suppressed where the expected type is inconsistent... */
    tydi_test(
      ~name="of_* not suggested for Int",
      ~code="let n : Int = of_¦",
      ~expect=None,
    ),
    /* ...but still suggested in unknown-type contexts */
    tydi_test(
      ~name="of_alfa_exp suggested in unknown context",
      ~code="of_alfa_e¦",
      ~expect=Some("xp "),
    ),
  ],
);

/* Where a `poly` is expected, an introduction form gets an implicit `typfun`
   (ImplicitQuantification), so it fits by the type under the `poly`. */
let implicit_typfun_tests = (
  "TyDi.ImplicitTypfun",
  [
    tydi_test(
      ~name="fun, at a quantified annotation",
      ~code="let id : a -> a = fu¦",
      ~expect=Some("n "),
    ),
    tydi_test(
      ~name="fun, at a written poly",
      ~code="let id : poly a -> a -> a = fu¦",
      ~expect=Some("n "),
    ),
    tydi_test(
      ~name="a constructor without an argument",
      ~code="type Color = + Red + Blue in let c : poly a -> Color = Re¦",
      ~expect=Some("d"),
    ),
    tydi_test(
      ~name="a constructor applied",
      ~code="let o : Option(a) = Som¦",
      ~expect=Some("e("),
    ),
    tydi_test(
      ~name="the head of a list",
      ~code="type Color = + Red + Blue in let c : poly a -> [Color] = Re¦",
      ~expect=Some("d::"),
    ),
    tydi_test(
      ~name="the first entry of a tuple",
      ~code=
        "type Color = + Red + Blue in let c : poly a -> (Color, Int) = Re¦",
      ~expect=Some("d,"),
    ),
    tydi_test(
      ~name="not a variable, which gets no typfun",
      ~code="let number = 1 in let n : poly a -> Int = numb¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="not a form of another type",
      ~code="let id : a -> a = tru¦",
      ~expect=None,
    ),
  ],
);

let operator_tests = (
  "TyDi.Operators",
  [
    tydi_test(
      ~name="Plus after int is exact match",
      ~code="let x : Int = 1 +¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="String concat exact match",
      ~code={|let x : String = "a" ++¦|},
      ~expect=None,
    ),
  ],
);

/* === Derived form-type tables (TyDiForms.Typ) ===
 * The const-mono and infix self-type tables are derived from the
 * grammar (lazily; forced once here). The golden sets below are the
 * old manual tables; derivation must reproduce them (Unknown
 * provenances normalized to Internal). */

let typ_t =
  Alcotest.testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal);

let of_infix_delim = Lazy.force(TyDiForms.Typ.of_infix_delim);
let of_const_mono_delim = Lazy.force(TyDiForms.Typ.of_const_mono_delim);
let of_leading_delim = Lazy.force(TyDiForms.Typ.of_leading_delim);

let unk = Typ.temp(Unknown(Internal));
let bool_ = Typ.temp(Atom(Bool));
let int_ = Typ.temp(Atom(Int));
let float_ = Typ.temp(Atom(Float));
let string_ = Typ.temp(Atom(String));

let golden_infix: list((string, Typ.t)) = [
  ("|>", unk),
  (",", Typ.temp(Prod([Unlabeled(unk), Unlabeled(unk)]))),
  ("::", Typ.temp(List(unk))),
  ("@", Typ.temp(List(unk))),
  (";", unk),
  ("&&", bool_),
  ("||", bool_),
  ("==.", bool_),
  ("==", bool_),
  ("!=", bool_),
  ("!=.", bool_),
  ("<", bool_),
  (">", bool_),
  ("<=", bool_),
  (">=", bool_),
  ("<.", bool_),
  (">.", bool_),
  ("<=.", bool_),
  (">=.", bool_),
  ("+", int_),
  ("-", int_),
  ("*", int_),
  ("/", int_),
  ("**", int_),
  ("+.", float_),
  ("-.", float_),
  ("*.", float_),
  ("/.", float_),
  ("**.", float_),
  ("++", string_),
];

let golden_const_mono: list((string, Typ.t)) = [
  ("true", bool_),
  ("false", bool_),
  ("\"\"", string_),
  ("_", unk),
];

/* The old manual leading-delimiter entries (minus typfun, whose manual
 * value contradicted derivation; see flagged_tests) */
let golden_leading: list((string, Typ.t)) = [
  ("fun ", Typ.temp(Arrow(unk, unk))),
  ("test ", Typ.temp(Prod([]))),
];

/* Entries the derivation yields that the manual tables lacked
 * (the drift the old header comment warned about) */
let derived_new: list((string, Typ.t)) = [
  ("()", Typ.temp(Prod([]))),
  ("[]", Typ.temp(List(unk))),
  ("{}", Typ.temp(Prod([]))),
];

/* Non-trivial leading entries the manual table lacked */
let derived_new_leading: list((string, Typ.t)) = [
  ("[ ", Typ.temp(List(unk))),
  ("forall ", bool_),
  ("hint ", Typ.temp(Prod([]))),
];

let table_entry_test = (table, (tok, ty)) =>
  Alcotest.test_case("entry [" ++ tok ++ "]", `Quick, () =>
    Alcotest.check(
      Alcotest.option(typ_t),
      tok,
      Some(ty),
      List.Assoc.find(table, tok, ~equal=String.equal),
    )
  );

let golden_infix_tests = (
  "TyDiForms.GoldenInfix",
  List.map(~f=table_entry_test(of_infix_delim), golden_infix),
);

let golden_const_mono_tests = (
  "TyDiForms.GoldenConstMono",
  List.map(~f=table_entry_test(of_const_mono_delim), golden_const_mono),
);

let golden_leading_tests = (
  "TyDiForms.GoldenLeading",
  List.map(~f=table_entry_test(of_leading_delim), golden_leading),
);

let derived_new_tests = (
  "TyDiForms.DerivedNew",
  List.map(
    ~f=table_entry_test(of_infix_delim @ of_const_mono_delim),
    derived_new,
  )
  @ List.map(~f=table_entry_test(of_leading_delim), derived_new_leading),
);

let absent = (table, tok) =>
  Alcotest.check(
    Alcotest.option(typ_t),
    tok,
    None,
    List.Assoc.find(table, tok, ~equal=String.equal),
  );

let flagged_tests = (
  "TyDiForms.Flagged",
  [
    /* The manual table claimed Bool for "\\/" but Exp-sort "\\/"
     * (LogicalOrLegacy) has no Exp MakeTerm case and lowers to a
     * hole, so its true self type is Unknown */
    Alcotest.test_case("legacy \\/ derives Unknown, not Bool", `Quick, () =>
      Alcotest.check(
        Alcotest.option(typ_t),
        "\\/",
        Some(unk),
        List.Assoc.find(of_infix_delim, "\\/", ~equal=String.equal),
      )
    ),
    /* "!" had a manual Bool entry but is not an infix delim in any
     * sort, so the entry was dead: never a suggestion candidate */
    Alcotest.test_case("prefix ! has no entry", `Quick, () =>
      absent(of_infix_delim, "!")
    ),
    /* The manual leading table used Poly(Var(""), unk) for typfun;
     * the minimal form's binder is a TPat hole. Behavior-identical:
     * the unk body makes both consistent with exactly the Poly (and
     * unknown) expectations. */
    Alcotest.test_case("typfun derives Poly with hole binder", `Quick, () =>
      Alcotest.check(
        Alcotest.option(typ_t),
        "typfun ",
        Some(Typ.temp(Poly(TPat.temp(EmptyHole), unk))),
        List.Assoc.find(of_leading_delim, "typfun ", ~equal=String.equal),
      )
    ),
    /* The manual leading table mapped the seven Drv of_* rows to
     * Unknown; their minimal forms have real quote types. Behavior
     * change: of_* is now suppressed where the expected type is
     * inconsistent with DrvQuoteTy (see TyDi.LeadingForms). */
    Alcotest.test_case("of_* derive DrvQuoteTy, not Unknown", `Quick, () =>
      Alcotest.check(
        Alcotest.list(Alcotest.option(typ_t)),
        "of_*",
        List.map(
          ~f=(s: DrvSort.t) => Some(Typ.temp(DrvQuoteTy(s))),
          DrvSort.[Jdmt, Ctx, Prop, Exp, Typ, Pat, TPat],
        ),
        List.map(
          ~f=
            tok =>
              List.Assoc.find(of_leading_delim, tok, ~equal=String.equal),
          [
            "of_jdmt ",
            "of_ctx ",
            "of_prop ",
            "of_alfa_exp ",
            "of_alfa_typ ",
            "of_alfa_pat ",
            "of_alfa_tpat ",
          ],
        ),
      )
    ),
    /* "=" is deliberately untyped; see TyDiForms.Typ.deliberately_untyped */
    Alcotest.test_case("labeled-tuple = has no entry", `Quick, () =>
      absent(of_infix_delim, "=")
    ),
    /* "{" (module literal) and "proof_object" are deliberately
     * untyped: their minimal-form types (Prod([]), ProofOf(<hole>))
     * are inconsistent with the instances they are used to build */
    Alcotest.test_case("module-literal { has no entry", `Quick, () =>
      absent(of_leading_delim, "{ ")
    ),
    Alcotest.test_case("proof_object has no entry", `Quick, () =>
      absent(of_leading_delim, "proof_object ")
    ),
    Alcotest.test_case("deliberately_untyped stays minimal", `Quick, () =>
      Alcotest.check(
        Alcotest.list(Alcotest.string),
        "deliberately_untyped",
        ["=", "{ ", "proof_object "],
        TyDiForms.Typ.deliberately_untyped,
      )
    ),
  ],
);

/* Every derived entry's token must be reachable through the
 * Delims machinery for some suggestion sort, so entries can't
 * outlive the grammar forms they were derived from */
let suggestible_tests = {
  let orphans = (table, delims) =>
    table
    |> List.map(~f=fst)
    |> List.filter(~f=tok => !List.mem(delims, tok, ~equal=String.equal));
  (
    "TyDiForms.Suggestible",
    [
      Alcotest.test_case("infix entries are infix delims", `Quick, () =>
        Alcotest.check(
          Alcotest.list(Alcotest.string),
          "orphans",
          [],
          orphans(
            of_infix_delim,
            TyDiForms.Delims.infix(Exp) @ TyDiForms.Delims.infix(Pat),
          ),
        )
      ),
      Alcotest.test_case("const-mono entries are operand delims", `Quick, () =>
        Alcotest.check(
          Alcotest.list(Alcotest.string),
          "orphans",
          [],
          orphans(
            of_const_mono_delim,
            TyDiForms.Delims.const_mono(Exp)
            @ TyDiForms.Delims.const_mono(Pat),
          ),
        )
      ),
      Alcotest.test_case("leading entries are leading delims", `Quick, () =>
        Alcotest.check(
          Alcotest.list(Alcotest.string),
          "orphans",
          [],
          orphans(
            of_leading_delim,
            TyDiForms.Delims.leading(Exp) @ TyDiForms.Delims.leading(Pat),
          ),
        )
      ),
    ],
  );
};

let type_tests = (
  "TyDi.Types",
  [
    tydi_test(
      ~name="Type variable completion: Int",
      ~code="let x : In¦",
      ~expect=Some("t"),
    ),
    tydi_test(
      ~name="Type variable completion: Bool",
      ~code="let x : Bo¦",
      ~expect=Some("ol"),
    ),
    tydi_test(
      ~name="Type variable completion: String",
      ~code="let x : St¦",
      ~expect=Some("ring"),
    ),
    tydi_test(
      ~name="Qualified type: dot label prefix match",
      ~code="module Mod = { type MyType = Int } in let x : Mod.My¦",
      ~expect=Some("Type"),
    ),
    tydi_test(
      ~name="Qualified type: dot label exact match",
      ~code="module Mod = { type MyType = Int } in let x : Mod.MyType¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Qualified type: dot label no match",
      ~code="module Mod = { type MyType = Int } in let x : Mod.Z¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="A type function is offered with its parenthesis",
      ~code="let x : Opti¦",
      ~expect=Some("on("),
    ),
    tydi_test(
      ~name="A curried type function is offered with its parenthesis",
      ~code="type Curried = abs a -> abs b -> (a, b) in let x : Curr¦",
      ~expect=Some("ied("),
    ),
    tydi_test(
      ~name="A type function as an argument is offered with its parenthesis",
      ~code="let x : Option(Eith¦",
      ~expect=Some("er("),
    ),
    tydi_test(
      ~name="A type function stands alone where any kind fits",
      ~code="type Maybe = Opti¦",
      ~expect=Some("on"),
    ),
    tydi_test(
      ~name="An alias of a type is offered as it is",
      ~code="type Pair = (Int, Int) in let x : Pa¦",
      ~expect=Some("ir"),
    ),
    tydi_test(
      ~name="A parameter of the type being defined",
      ~code="type Tree(elem) = + Leaf + Node(el¦",
      ~expect=Some("em"),
    ),
    tydi_test(
      ~name="The type being defined, with its parenthesis",
      ~code="type Tree(elem) = + Leaf + Node(Tr¦",
      ~expect=Some("ee("),
    ),
    tydi_test(
      ~name="A recursive type without parameters",
      ~code="type Nested = + Leaf + Node(Nes¦",
      ~expect=Some("ted"),
    ),
    tydi_test(
      ~name="A type variable bound by typfun",
      ~code="typfun elem -> fun x : el¦",
      ~expect=Some("em"),
    ),
    tydi_test(
      ~name="No type is offered as a constructor's name",
      ~code="type Shape = + Opti¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="No base type is offered as a constructor's name",
      ~code="type Shape = + In¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="No type keyword is offered as a constructor's name",
      ~code="type Shape = + ab¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="abs is not offered where a proper type is expected",
      ~code="let x : ab¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="abs is offered where any kind fits",
      ~code="type Alias = ab¦",
      ~expect=Some("s "),
    ),
  ],
);

let suppression_tests = (
  "TyDi.Suppression",
  [
    /* In dot position, only dot_labels are suggested, not context variables */
    tydi_test(
      ~name="Dot position suppresses general suggestions",
      ~code="let m : (x=Int) = (x=1) in let ab = 1 in m.a¦",
      ~expect=None /* "ab" from context is suppressed */
    ),
    /* A label is offered only the tuple's labels, so a prefix none of them
       extends gets no suggestion */
    tydi_test(
      ~name="Dot position: non-matching label prefix",
      ~code="let m : (abc=Int) = (abc=1) in let xyz = 1 in m.x¦",
      ~expect=None /* "xyz" from context is suppressed */
    ),
  ],
);

let qualified_tests = (
  "TyDi.Qualified",
  [
    /* Direct match: module member type matches expected type */
    tydi_test(
      ~name="Qualified: direct field match",
      ~code="let m : (x=Int, y=Int) = (x=1, y=2) in let n : Int = m.¦",
      ~expect=None /* No prefix typed after dot yet — dot_labels take over */
    ),
    tydi_test(
      ~name="Qualified: direct field via module prefix",
      ~code="let mm : (empty=String) = (empty=\"\") in let x : String = mm¦",
      ~expect=Some(".empty"),
    ),
    tydi_test(
      ~name="Qualified: function application field",
      ~code=
        "let mm : (double=Int -> Int) = (double=fun n -> n * 2) in let x : Int = mm¦",
      ~expect=Some(".double("),
    ),
    /* Prefix matching: partial module name */
    tydi_test(
      ~name="Qualified: partial module name prefix",
      ~code=
        "let math : (square=Int -> Int) = (square=fun n -> n * n) in let x : Int = ma¦",
      ~expect=Some("th.square("),
    ),
    /* Multiple fields: picks first alphabetically */
    tydi_test(
      ~name="Qualified: alphabetical ordering",
      ~code=
        "let mm : (beta=Int, alpha=Int) = (beta=2, alpha=1) in let x : Int = mm¦",
      ~expect=Some(".alpha"),
    ),
    /* Only consistent fields suggested */
    tydi_test(
      ~name="Qualified: only type-consistent fields",
      ~code=
        "let mm : (name=String, age=Int) = (name=\"a\", age=1) in let x : Int = mm¦",
      ~expect=Some(".age"),
    ),
    /* Lookahead: qualified suggestion in Bool context via comparison */
    tydi_test(
      ~name="Qualified: lookahead in Bool context",
      ~code="let mm : (count=Int) = (count=0) in let b : Bool = mm¦",
      ~expect=Some(".count"),
    ),
    /* No qualified suggestions when module has no matching fields */
    tydi_test(
      ~name="Qualified: no match when field types don't match",
      ~code="let mm : (name=String) = (name=\"a\") in let x : Int = mm¦",
      ~expect=None,
    ),
    /* Module keyword syntax */
    tydi_test(
      ~name="Qualified: module keyword with capitalized name",
      ~code="module M = {let x = 1} in let n : Int = M.¦",
      ~expect=None /* In dot position, dot_labels handle it */
    ),
    tydi_test(
      ~name="Qualified: module keyword prefix match",
      ~code="module Mm = {let val = 1} in let n : Int = Mm¦",
      ~expect=Some(".val"),
    ),
    /* Module name that shadows a builtin type alias should not
     * cause the module itself to be suggested as an operand */
    tydi_test(
      ~name="Qualified: type-name module, no matching fields",
      ~code="module String = {let empty = \"\"} in let i : Int = Str¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Qualified: type-name module with matching field",
      ~code=
        "module String = {let empty = \"\"; let length = string_length} in let i : Int = Str¦",
      ~expect=Some("ing.length("),
    ),
  ],
);

/* Base type names (Int, String, Bool, Float, Nat, SInt) have Exp/Pat-sort
 * molds but no type entry in TyDiForms, so without filtering they'd get
 * Unknown type and match any expected type. Verify they're suppressed in
 * Exp and Pat positions but still work in Typ position. */
let base_typ_suppression_tests = (
  "TyDi.BaseTypSuppression",
  [
    tydi_test(
      ~name="Nat not suggested as Exp operand",
      ~code="let x : Int = Na¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Nat not suggested as Pat operand over constructor",
      ~code="fun x : +None +Some(Int) -> case x | No¦",
      ~expect=Some("ne"),
    ),
    tydi_test(
      ~name="SInt not suggested as Exp operand",
      ~code="let x : Int = SI¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Nat still suggested in Typ position",
      ~code="let x : Na¦",
      ~expect=Some("t"),
    ),
  ],
);

/* Cursor inspector sort tests — verify that CI returns the correct
 * sort for various cursor positions, especially module holes. */
let ci_sort = (code: string): option(Sort.t) => {
  let actions = Test_Editing.mk(code);
  let z = Test_Editing.perform(Zipper.init(), actions);
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  Indicated.ci_of(z, info_map) |> Option.map(~f=Info.sort_of);
};

let ci_sort_test = (~name, ~code, ~expect) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.check(
      Alcotest.option(
        Alcotest.testable(Fmt.using(Sort.show, Fmt.string), Sort.equal),
      ),
      name,
      expect,
      ci_sort(code),
    )
  );

let ci_sort_tests = (
  "CI.ModuleHoleSort",
  [
    ci_sort_test(
      ~name="Hole in module body has Mod sort",
      ~code="{ let x = 1; ¦ }",
      ~expect=Some(Mod),
    ),
    ci_sort_test(
      ~name="Hole in expression context has Exp sort",
      ~code="let x = ¦ in x",
      ~expect=Some(Exp),
    ),
    ci_sort_test(
      ~name="Trailing hole in module body has Mod sort",
      ~code="{ ¦ }",
      ~expect=Some(Mod),
    ),
  ],
);

/* TyDi.suggest(~prefix) skips qualified entries that cannot start with
   the typed token. It must not change what set_buffer keeps: the
   suggestions that start with the token, in order. */
let prefix_pruning_is_exact = code => {
  let actions = Test_Editing.mk(code);
  let z = Test_Editing.perform(Zipper.init(), actions);
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (Indicated.ci_for_completion(z, info_map), TyDi.token_to_left(z)) {
  | (Some(ci), Some(tok)) =>
    let kept = l =>
      l
      |> List.filter(~f=({ content, _ }: TyDiSuggestion.t) =>
           String.is_prefix(content, ~prefix=tok)
         )
      |> List.map(~f=({ content, _ }: TyDiSuggestion.t) => content);
    let all = kept(TyDi.suggest(ci, z));
    check(list(string), code, all, kept(TyDi.suggest(~prefix=tok, ci, z)));
    all;
  | _ => fail("no completion point in " ++ code)
  };
};

let math = "let math : (square=Int -> Int) = (square=fun n -> n * n) in let x : Int = ma¦";

let prefix_pruning_tests = (
  "TyDi.PrefixPruning",
  [
    test_case("same suggestions kept, with and without", `Quick, () => {
      List.iter(
        ~f=code => ignore(prefix_pruning_is_exact(code)),
        [
          "let mm : (empty=String) = (empty=\"\") in let x : String = mm¦",
          "let mm : (double=Int -> Int) = (double=fun n -> n * 2) in let x : Int = mm¦",
          math,
          "let mm : (count=Int) = (count=0) in let b : Bool = mm¦",
          "let m = { type T = Int; let value = 1 } in m.va¦",
          "let x : String = St¦",
          "let x : Int = Str¦",
          "let x : Bool = Li¦",
          "let x : [Int] = Li¦",
          "let x : Int = 12¦",
        ],
      )
    }),
    /* The control: a qualified suggestion is still offered, so the
       comparison above covers entries the pruning keeps. */
    test_case("a module-typed variable still completes", `Quick, () =>
      check(
        bool,
        "some math. suggestion",
        true,
        List.exists(
          ~f=c => String.is_prefix(c, ~prefix="math."),
          prefix_pruning_is_exact(math),
        ),
      )
    ),
  ],
);

/* Typing a recursive call: inside its own definition, a let-bound
   function is in scope at the definition's synthesized type, so completion
   offers it applied, `foo(`. A let whose definition does not mention its
   binder is analyzed once, and the ctxs recorded under the definition must
   still show the binder at that type and not at the pattern's `?`, which
   would offer a bare `foo` (a type error after `x +`). */
let completion_at = (code: string): (list(string), Ctx.t) => {
  let z = Test_Editing.perform(Zipper.init(), Test_Editing.mk(code));
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (Indicated.ci_for_completion(z, info_map), TyDi.token_to_left(z)) {
  | (Some(ci), Some(tok)) => (
      TyDi.suggest(ci, z)
      |> List.filter(~f=({ content, _ }: TyDiSuggestion.t) =>
           String.is_prefix(content, ~prefix=tok)
         )
      |> List.map(~f=({ content, _ }: TyDiSuggestion.t) => content),
      Info.ctx_of(ci),
    )
  | _ => fail("no completion point in " ++ code)
  };
};

let recursive_call_test = (~name, ~code) =>
  test_case(
    name,
    `Quick,
    () => {
      let (suggestions, ctx) = completion_at(code);
      let offered = s => List.mem(suggestions, s, ~equal=String.equal);
      check(
        option(string),
        "foo's type at the caret",
        Some("Int -> Int"),
        Ctx.lookup_var(ctx, "foo")
        |> Option.map(~f=(v: Ctx.var_entry) => Typ.pretty_print(v.typ)),
      );
      check(bool, "offers foo(", true, offered("foo("));
      check(bool, "does not offer a bare foo", false, offered("foo"));
    },
  );

let recursive_call_tests = (
  "TyDi.RecursiveCall",
  [
    recursive_call_test(
      ~name="let-bound function",
      ~code="let foo = fun (x : Int) -> x + fo¦ in foo(1)",
    ),
    recursive_call_test(
      ~name="let-bound function in a module",
      ~code="module M = { let foo = fun (x : Int) -> x + fo¦ } in M.foo(1)",
    ),
  ],
);

/* A type binder that reuses a name in scope is renamed with its scope
   (Typ.unshadow); completion offers the name as written, never the
   renamed one, which would not parse. */
let renamed_type_name_tests = (
  "TyDi.RenamedTypeName",
  [
    tydi_test(
      ~name="An alias shadowing a type variable completes as written",
      ~code="typfun Tee -> type Tee = Int in let x : Te¦ = 1 in x",
      ~expect=Some("e"),
    ),
  ],
);

/* Fast typing (faster than the 225ms statics debounce): edits run calculate
   with StaticsMode.Defer (old statics), then RefreshStatics runs calculate
   with is_edited=false and StaticsMode.Force (new statics). */
let fast_typing_tests = {
  open Web;
  let core_settings = {
    ...CoreSettings.on,
    dynamics: false,
  };
  let web_settings = {
    ...Settings.Model.init,
    core: core_settings,
  };
  let mk_cws = () =>
    CodeWithStatics.Model.mk(Editor.Model.mk(~root=Exp, Zipper.init()));
  let calc = (~is_edited, ~statics_mode, m: CodeWithStatics.Model.t) =>
    CodeWithStatics.Update.calculate(
      ~settings=core_settings,
      ~is_edited,
      ~statics_mode,
      ~stitch=Fn.id,
      ~dynamics=Dynamics.Map.empty,
      ~is_dynamic_term=false,
      m,
    );
  let step = (~statics_mode, action: CodeEditable.Update.t, m) => {
    let u = CodeEditable.Update.update(~settings=web_settings, action, m);
    calc(~is_edited=u.is_edit, ~statics_mode, u.model);
  };
  let type_fast = (s: string, m: CodeWithStatics.Model.t) =>
    String.to_list(s)
    |> List.fold_left(~init=m, ~f=(m, ch) =>
         step(~statics_mode=Defer, Perform(Insert(String.of_char(ch))), m)
       );
  let refresh_statics = (m: CodeWithStatics.Model.t) =>
    calc(~is_edited=false, ~statics_mode=Force, m);
  let buffer_of = (m: CodeWithStatics.Model.t) =>
    TyDi.get_unparsed_buffer(m.editor.state.zipper);
  let program_of = (m: CodeWithStatics.Model.t) =>
    m.editor.state.zipper
    |> Zipper.unselect_and_zip(~erase_buffer=true)
    |> Printer.of_segment(~holes="?", ~refractors=[]);
  let clear_debounce_timer = () => {
    CodeWithStatics.StaticsDebounce.force_on_next := true;
    ignore(
      CodeWithStatics.StaticsDebounce.consume(
        ~is_edited=false, ~schedule_refresh=() =>
        ()
      ),
    );
  };
  (
    "TyDi.FastTyping",
    [
      test_case(
        "offers completion when late statics arrive after fast typing",
        `Quick,
        () => {
          let m = mk_cws() |> type_fast("let geo = 1 in geo + ge");
          check(
            option(string),
            "no suggestion yet while statics are deferred",
            None,
            buffer_of(m),
          );
          let before_program = program_of(m);
          let before_caret =
            Zipper.Caret.point(
              m.editor.syntax.measured,
              m.editor.state.zipper,
            );
          let before_relatives = m.editor.state.zipper.relatives;
          let m = refresh_statics(m);
          check(
            option(string),
            "offers geo suffix after late statics arrive",
            Some("o"),
            buffer_of(m),
          );
          check(
            string,
            "program is unchanged",
            before_program,
            program_of(m),
          );
          check(
            bool,
            "caret position is unchanged",
            true,
            Util.Point.equal(
              before_caret,
              Zipper.Caret.point(
                m.editor.syntax.measured,
                m.editor.state.zipper,
              ),
            )
            && Poly.equal(before_relatives, m.editor.state.zipper.relatives),
          );
          check(
            bool,
            "syntax cache includes the buffer piece for rendering",
            true,
            !List.is_empty(m.editor.syntax.selection_ids)
            && List.equal(
                 Id.equal,
                 m.editor.syntax.selection_ids,
                 Selection.selection_ids(m.editor.state.zipper.selection),
               ),
          );
          /* Tab accepts the newly offered completion. */
          let accepted = step(~statics_mode=Force, TAB, m);
          check(
            string,
            "Tab accepts geo",
            "let geo = 1 in geo + geo",
            program_of(accepted),
          );
        },
      ),
      test_case(
        "does not come back after Escape before late statics arrive",
        `Quick,
        () => {
          let m =
            mk_cws()
            |> type_fast("let geo = 1 in geo + ge")
            |> step(~statics_mode=Normal, Perform(Unselect(None)))
            |> refresh_statics;
          check(
            option(string),
            "Escape suppresses late completion",
            None,
            buffer_of(m),
          );
        },
      ),
      test_case(
        "does not come back after Escape followed by another statics refresh",
        `Quick,
        () => {
          let m =
            mk_cws()
            |> type_fast("let geo = 1 in geo + ge")
            |> refresh_statics;
          check(
            option(string),
            "offered initially",
            Some("o"),
            buffer_of(m),
          );
          let m =
            m
            |> step(~statics_mode=Normal, Perform(Unselect(None)))
            |> refresh_statics;
          check(
            option(string),
            "stays dismissed on later refresh",
            None,
            buffer_of(m),
          );
        },
      ),
      test_case(
        "does not come back after moving the caret before late statics arrive",
        `Quick,
        () => {
          /* Move left and back right to the same spot before statics arrive. */
          let m =
            mk_cws()
            |> type_fast("let geo = 1 in geo + ge")
            |> step(
                 ~statics_mode=Normal,
                 Perform(Move(Local(Left, ByChar))),
               )
            |> step(
                 ~statics_mode=Normal,
                 Perform(Move(Local(Right, ByChar))),
               )
            |> refresh_statics;
          check(
            option(string),
            "caret move suppresses late completion",
            None,
            buffer_of(m),
          );
        },
      ),
      test_case(
        "late statics replace or withdraw a suggestion made from old ones",
        `Quick,
        () => {
          /* Statics know geo; then the binding is renamed and "e" typed
             after the "g", all before statics catch up. */
          let rename_geo = (last_char: string) => {
            let move = (dir, m) =>
              Fn.apply_n_times(
                ~n=String.length(" = 1 in g"),
                step(
                  ~statics_mode=Normal,
                  Perform(Move(Local(dir, ByChar))),
                ),
                m,
              );
            mk_cws()
            |> type_fast("let geo = 1 in g")
            |> refresh_statics
            |> move(Left)
            |> step(
                 ~statics_mode=Defer,
                 Perform(Destruct(Local(Left, ByChar))),
               )
            |> type_fast(last_char)
            |> move(Right)
            |> type_fast("e");
          };
          let check_refresh = (~program, ~expected, m) => {
            check(string, "program", program, program_of(m));
            check(
              option(string),
              "old statics still suggest geo",
              Some("o"),
              buffer_of(m),
            );
            check(
              option(string),
              "suggestion follows the new statics",
              expected,
              buffer_of(refresh_statics(m)),
            );
          };
          rename_geo("m")
          |> check_refresh(~program="let gem = 1 in ge", ~expected=Some("m"));
          rename_geo("")
          |> check_refresh(~program="let ge = 1 in ge", ~expected=None);
        },
      ),
      test_case(
        "RefreshStatics takes no undo step and does not request scroll",
        `Quick,
        () => {
        Fun.protect(
          ~finally=clear_debounce_timer,
          () => {
            let scratch =
              ScratchMode.Model.{
                current: 0,
                scratchpads: [ScratchMode.Scratchpad.blank_code("S")],
              };
            let editor_of = (s: ScratchMode.Model.t) =>
              switch (List.nth_exn(s.scratchpads, 0).kind) {
              | Code({ editor, _ }) => editor.editor
              | Drv(_) => fail("expected code scratchpad")
              };
            let dispatch = (a: ScratchMode.Update.t, s: ScratchMode.Model.t) => {
              let u =
                ScratchMode.Update.update(
                  ~schedule_action=_ => (),
                  ~settings=web_settings,
                  ~is_documentation=false,
                  a,
                  s,
                );
              let s' =
                ScratchMode.Update.calculate(
                  ~settings=core_settings,
                  ~autoprobe_mode=AutoProbe.Off,
                  ~schedule_action=_ => (),
                  ~is_edited=u.is_edit,
                  u.model,
                );
              (u, s');
            };
            let s =
              String.to_list("let geo = 1 in geo + ge")
              |> List.fold_left(~init=scratch, ~f=(s, ch) =>
                   snd(
                     dispatch(
                       CellAction(
                         MainEditor(Perform(Insert(String.of_char(ch)))),
                       ),
                       s,
                     ),
                   )
                 );
            check(
              option(string),
              "deferred before RefreshStatics",
              None,
              buffer_of(editor_of(s)),
            );
            let (u, s) = dispatch(RefreshStatics, s);
            check(bool, "RefreshStatics is not historic", false, u.historic);
            check(bool, "RefreshStatics is not an edit", false, u.is_edit);
            check(
              bool,
              "RefreshStatics does not scroll",
              true,
              Poly.equal(u.scroll, Updated.Never),
            );
            check(
              option(string),
              "RefreshStatics populates completion buffer",
              Some("o"),
              buffer_of(editor_of(s)),
            );
          },
        )
      }),
      test_case(
        "does not rebuild syntax when no suggestion is possible on late statics",
        `Quick,
        () => {
          /* Trailing space: no suggestion possible. */
          let m_space = mk_cws() |> type_fast("let geo = 1 in geo + ");
          let td_space = m_space.editor.syntax.term_data;
          let m_space = refresh_statics(m_space);
          check(
            option(string),
            "no suggestion after space",
            None,
            buffer_of(m_space),
          );
          check(
            bool,
            "term_data reused after space",
            true,
            phys_equal(td_space, m_space.editor.syntax.term_data),
          );
          /* Exact match: no suggestion offered. */
          let m_exact = mk_cws() |> type_fast("let geo = 1 in geo");
          let td_exact = m_exact.editor.syntax.term_data;
          let m_exact = refresh_statics(m_exact);
          check(
            option(string),
            "no suggestion on exact match",
            None,
            buffer_of(m_exact),
          );
          check(
            bool,
            "term_data reused on exact match",
            true,
            phys_equal(td_exact, m_exact.editor.syntax.term_data),
          );
          /* 1-char token below min_prefix_len (not a missing shard). */
          let m_short = mk_cws() |> type_fast("let geo = 1 in g");
          let td_short = m_short.editor.syntax.term_data;
          let m_short = refresh_statics(m_short);
          check(
            option(string),
            "no suggestion on 1-char identifier",
            None,
            buffer_of(m_short),
          );
          check(
            bool,
            "term_data reused on 1-char identifier",
            true,
            phys_equal(td_short, m_short.editor.syntax.term_data),
          );
        },
      ),
      test_case(
        "Editor.Update.calculate default statics_fresh refreshes completion",
        `Quick,
        () => {
          /* Stitched modes (CodeExerciseMode, TutorialMode,
             DerivationExerciseMode) sync model.editors via
             Editor.Update.calculate directly without ~statics_fresh. */
          let m = mk_cws() |> type_fast("let geo = 1 in geo + ge");
          let stale_statics = m.statics;
          let ed = m.editor;
          check(
            option(string),
            "no buffer before fresh statics",
            None,
            TyDi.get_unparsed_buffer(ed.state.zipper),
          );
          /* Same statics reference: stays pending, no buffer. */
          let ed =
            Editor.Update.calculate(
              ~settings=core_settings,
              ~autoprobe_mode=AutoProbe.Off,
              ~is_edited=false,
              stale_statics,
              Dynamics.Map.empty,
              ed,
            );
          check(
            option(string),
            "still no buffer with stale statics",
            None,
            TyDi.get_unparsed_buffer(ed.state.zipper),
          );
          /* Fresh statics arrive: completion appears. */
          let fresh_statics =
            CachedStatics.init(
              ~settings=core_settings,
              ~stitch=Fn.id,
              ~root=Exp,
              ~is_dynamic_term=false,
              ed.state.zipper,
            );
          let ed =
            Editor.Update.calculate(
              ~settings=core_settings,
              ~autoprobe_mode=AutoProbe.Off,
              ~is_edited=false,
              fresh_statics,
              Dynamics.Map.empty,
              ed,
            );
          check(
            option(string),
            "completion offered when fresh statics arrive",
            Some("o"),
            TyDi.get_unparsed_buffer(ed.state.zipper),
          );
        },
      ),
      test_case(
        "TyDi.can_offer and TyDi.set_buffer both refuse a parsed LLM buffer",
        `Quick,
        () => {
          let (z, ci) = typed_with_ci("let geo = 1 in ge¦");
          check(
            bool,
            "normal empty selection can offer",
            true,
            TyDi.can_offer(z),
          );
          let z_llm =
            switch (Buffer.go(~ci, Set(LLM("1")), z)) {
            | Ok(z') => z'
            | Error(_) => fail("expected LLM buffer to be set")
            };
          check(
            bool,
            "parsed buffer is refused by can_offer",
            false,
            TyDi.can_offer(z_llm),
          );
          check(
            bool,
            "parsed buffer is refused by set_buffer",
            true,
            Option.is_none(TyDi.set_buffer(~ci, z_llm)),
          );
        },
      ),
    ],
  );
};

let tests = [
  ("TyDi.Shadowed", shadowed_alias_tests),
  renamed_type_name_tests,
  fast_typing_tests,
  dot_label_tests,
  entry_label_tests,
  variable_tests,
  constructor_tests,
  operand_tests,
  leading_form_tests,
  operator_tests,
  implicit_typfun_tests,
  golden_infix_tests,
  golden_const_mono_tests,
  golden_leading_tests,
  derived_new_tests,
  flagged_tests,
  suggestible_tests,
  type_tests,
  suppression_tests,
  qualified_tests,
  prefix_pruning_tests,
  recursive_call_tests,
  base_typ_suppression_tests,
  ci_sort_tests,
];
