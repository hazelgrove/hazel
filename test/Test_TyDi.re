open Alcotest;
open Haz3lcore;
open Language;

let ci_at_caret = (z: Zipper.t): option(Info.t) => {
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  Indicated.ci_for_completion(z, info_map);
};

/* Build a zipper with caret at the indicated position (¦),
 * compute statics, and return TyDi's suggestion buffer. */
let typed_with_ci = (code: string): (Zipper.t, option(Info.t)) => {
  let z = Test_Editing.perform(Zipper.init(), Test_Editing.mk(code));
  (z, ci_at_caret(z));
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
  let+ z = Buffer.buffer_accept(~ci, z, ~root=Exp);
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
  /* Typed in, each of these would take most of a second. */
  let ci_when_loaded = code => ci_at_caret(Test_Editing.parse_zipper(code));
  let test = (name, ~of_t, ~then_="let z : Int = xy¦", expect) =>
    test_case(
      name,
      `Quick,
      () => {
        let (xyz, xyw) = of_t;
        let ci =
          ci_when_loaded(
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
    /* Its own type names no alias, but the expected one does. */
    test_case(
      "A livelit",
      `Quick,
      () => {
        let offered = f => {
          let ci =
            ci_when_loaded(
              "type T = Bool in let f = fun (b : T) -> b in type T = Int in let g = fun (b : T) -> b in "
              ++ f
              ++ "(xy¦)",
            );
          TyDiCtx.suggest_variable(Option.value_exn(ci))
          |> List.map(~f=(s: TyDiSuggestion.t) => s.content)
          |> List.filter(~f=String.is_prefix(~prefix="^"));
        };
        check(list(string), "for a Bool", [], offered("f"));
        check(list(string), "for an Int", ["^slider"], offered("g"));
      },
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
    tydi_test(
      ~name="First entry inside closed parentheses",
      ~code="let p : (width=Int, height=Int) = (wi¦)",
      ~expect=Some("dth="),
    ),
    tydi_test(
      ~name="Not offered bare in a function body",
      ~code="let f : Int -> (width=Int, height=Int) = fun x -> wi¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Not offered bare as the value of a labeled entry",
      ~code="let p : (width=(width=Int, x=Int)) = (width=wi¦)",
      ~expect=None,
    ),
    tydi_test(
      ~name="Not offered bare in a let body",
      ~code="let p : (width=Int, height=Int) = let y = 1 in wi¦",
      ~expect=None,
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
    tydi_test(
      ~name="Singleton labeled tuple suggests open application without )",
      ~code="let myf : Int -> Int = fun x -> x in let p : (a=Int) = my¦",
      ~expect=Some("f("),
    ),
    tydi_test(
      ~name="List lookahead works through a type alias",
      ~code="type Ints = [Int] in let num = 1 in let xs : Ints = nu¦",
      ~expect=Some("m::"),
    ),
    tydi_test(
      ~name="Tuple lookahead not offered in nested tuple position",
      ~code="let val = 1 in let x : (Int, (Int, String)) = (1, va¦)",
      ~expect=None,
    ),
    tydi_test(
      ~name="Tuple lookahead not offered before outer comma",
      ~code="let val = 1 in let x : ((Int, String), Int) = (va¦, 1)",
      ~expect=None,
    ),
    tydi_test(
      ~name="Tuple lookahead not offered inside list literal",
      ~code="let val = 1 in let xs : [(Int, String)] = [va¦]",
      ~expect=None,
    ),
    tydi_test(
      ~name="Tuple lookahead not offered in bare fun body",
      ~code="let val = 1 in let f : Int -> (Int, String) = fun _ -> va¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Tuple lookahead not offered in bare case branch",
      ~code="let val = 1 in let x : (Int, String) = case 1 | 1 => va¦ end",
      ~expect=None,
    ),
    tydi_test(
      ~name="Tuple lookahead still offered inside parenthesized nested tuple",
      ~code="let val = 1 in let x : (Int, (Int, String)) = (1, (va¦))",
      ~expect=Some("l,"),
    ),
    tydi_test(
      ~name="Pattern tuple lookahead not offered in nested tuple pattern",
      ~code="let x : (Int, (Int, String)) = ? in let (a, va¦) = x in val + 1",
      ~expect=None,
    ),
    tydi_test(
      ~name="Pattern co-ctx does not suggest sibling-bound tuple variable",
      ~code="let (ab¦, abc) = (1, 2) in abc",
      ~expect=None,
    ),
    tydi_test(
      ~name="Pattern co-ctx does not suggest sibling-bound cons variable",
      ~code="let ab¦ :: abc = [1, 2] in abc",
      ~expect=None,
    ),
    tydi_test(
      ~name=
        "Pattern co-ctx still suggests unbound variable with other sibling",
      ~code="let (ab¦, xyz) = (1, 2) in abc",
      ~expect=Some("c"),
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
      ~name="Constructor already applied in pattern",
      ~code="fun x : Option(Int) -> case x | So¦(y) => y end",
      ~expect=Some("me"),
    ),
    tydi_test(
      ~name=
        "Unapplied constructor not offered where function pattern expected",
      ~code="let So¦ : Int -> Option(Int) = ? in 1",
      ~expect=None,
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
    test_case(
      "A comma can introduce fields with labels",
      `Quick,
      () => {
        let offered = (src, expected) => {
          let ci =
            ci_at_caret(Test_Editing.parse_zipper(src)) |> Option.value_exn;
          check(
            bool,
            src,
            expected,
            List.exists(
              TyDiForms.suggest_operator(ci), ~f=(s: TyDiSuggestion.t) =>
              String.equal(s.content, ",")
            ),
          );
        };
        offered("let t : (a=Int, b=Bool) = v¦", true);
        offered("let t : (Int, b=Bool) = v¦", true);
        offered("let t : (Int, Bool) = v¦", true);
        offered("let t : Int = v¦", false);
        offered("let v¦ : (a=Int, b=Bool) = ? in v", true);
        offered("let v¦ : Int = ? in v", false);
      },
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
      ~name="A module's type function is offered with its parenthesis",
      ~code=
        "module M = { type ListM(a) = (a, a) } in let x : M.Li¦ = (1, 1) in x",
      ~expect=Some("stM("),
    ),
    tydi_accept_test(
      ~name="Accept: a module's type function takes its arguments",
      ~code="module M = { type ListM(a) = (a, a) } in let x : M.Li¦",
      ~expect=
        Some("module M = { type ListM(a) = (a, a) } in let x : M.ListM(¦?"),
    ),
    tydi_test(
      ~name="Another name for a module's type function",
      ~code=
        "module M = { type ListM(a) = (a, a); type Other = ListM } in let x : M.Ot¦",
      ~expect=Some("her("),
    ),
    tydi_test(
      ~name="A module's type function as an argument",
      ~code="module M = { type ListM(a) = (a, a) } in let x : Option(M.Li¦",
      ~expect=Some("stM("),
    ),
    tydi_test(
      ~name="A module's type function stands alone where any kind fits",
      ~code="module M = { type ListM(a) = (a, a) } in type T = M.Li¦",
      ~expect=Some("stM"),
    ),
    tydi_test(
      ~name="A module's type function that has its arguments already",
      ~code="module M = { type ListM(a) = (a, a) } in let x : M.Li¦(Int)",
      ~expect=Some("stM"),
    ),
    tydi_test(
      ~name="A module's type of kind Type stands alone",
      ~code=
        "module M = { type ListM(a) = (a, a); type Single = Int } in let x : M.Si¦",
      ~expect=Some("ngle"),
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
      ~name="A variable that the definition calls otherwise is not offered",
      ~code="let f : poly elem -> elem -> elem = typfun b -> fun x : el¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="A variable of the annotation is offered in the definition",
      ~code="let f : poly elem -> elem -> elem = fun x : el¦",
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
    tydi_test(
      ~name=
        "poly is offered in a let annotation despite implicit quantification",
      ~code="let x : po¦",
      ~expect=Some("ly "),
    ),
    tydi_test(
      ~name=
        "rec is offered in a let annotation despite implicit quantification",
      ~code="let x : re¦",
      ~expect=Some("c "),
    ),
    tydi_test(
      ~name=
        "proof_of is offered in a let annotation despite implicit quantification",
      ~code="let x : pr¦",
      ~expect=Some("oof_of "),
    ),
    tydi_test(
      ~name="a poly-bound type variable completes in a let annotation",
      ~code="let f : poly elem -> el¦",
      ~expect=Some("em"),
    ),
    tydi_test(
      ~name="an implicitly quantified type variable completes at a later use",
      ~code="let f : elem -> el¦",
      ~expect=Some("em"),
    ),
    tydi_test(
      ~name=
        "an implicitly quantified type variable suppresses when typed in full",
      ~code="let f : elem -> elem¦",
      ~expect=None,
    ),
    tydi_test(
      ~name=
        "a typfun-bound type variable completes in an inner let annotation",
      ~code="typfun elem -> let x : el¦",
      ~expect=Some("em"),
    ),
    tydi_test(
      ~name="base types are not offered where a product type is expected",
      ~code="type T = (a=Int, ...In¦)",
      ~expect=None,
    ),
    tydi_test(
      ~name=
        "non-product alias is not offered where a product type is expected",
      ~code="type MyInt = Int in type T = (a=Int, ...My¦)",
      ~expect=None,
    ),
    tydi_test(
      ~name="product alias is offered where a product type is expected",
      ~code="type MyProd = (b=Int) in type T = (a=Int, ...My¦)",
      ~expect=Some("Prod"),
    ),
    tydi_test(
      ~name="poly is not offered where a product type is expected",
      ~code="type T = (a=Int, ...po¦)",
      ~expect=None,
    ),
    tydi_test(
      ~name="rec is offered where a product type is expected",
      ~code="type T = (a=Int, ...re¦)",
      ~expect=Some("c "),
    ),
    tydi_test(
      ~name=
        "sum type function is not offered where a product type is expected",
      ~code="type T = (a=Int, ...Op¦)",
      ~expect=None,
    ),
    tydi_test(
      ~name=
        "product type function is offered where a product type is expected",
      ~code="type Pair(a) = (fst=a, snd=a) in type T = (a=Int, ...Pa¦)",
      ~expect=Some("ir("),
    ),
    tydi_test(
      ~name="type application prefers type function over plain type alias",
      ~code=
        "type Pair = (Int, Int) in type ParamProd(a) = (a, Int) in let x : Pa¦(Int)",
      ~expect=Some("ramProd"),
    ),
    tydi_test(
      ~name="base type is not offered as callee of a type application",
      ~code="let x : In¦(Int)",
      ~expect=None,
    ),
    tydi_test(
      ~name="type keyword is not offered as callee of a type application",
      ~code="let x : re¦(Int)",
      ~expect=None,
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
    tydi_test(
      ~name="Function application through a type alias",
      ~code=
        "type Fn = Int -> String in let myf : Fn = fun n -> \"a\" in let s : String = my¦",
      ~expect=Some("f("),
    ),
    tydi_test(
      ~name="Qualified: function application field through a type alias",
      ~code=
        "type Fn = Int -> String in let mm : (f=Fn) = (f=fun n -> \"a\") in let s : String = mm¦",
      ~expect=Some(".f("),
    ),
    tydi_test(
      ~name="Qualified: recursive labeled tuple field",
      ~code=
        "type Node = rec t -> (val=Int, next=t) in let nd : Node = ? in let x : Int = nd¦",
      ~expect=Some(".val"),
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

/* TyDi.suggest(~prefix) skips names that cannot start with the typed token.
   It must not change what set_buffer keeps: the suggestions that start with
   the token, in order. The caret is at the `¦`. */
let prefix_pruning_is_exact = code => {
  /* Read at once, with the caret put at the end: typing it takes longer than
     the suggestions. */
  let caret = String.substr_index_exn(code, ~pattern="¦");
  let after = String.drop_prefix(code, caret + String.length("¦"));
  let z =
    PersistentZipper.of_slide_text(String.prefix(code, caret) ++ after)
    |> PersistentZipper.unpersist(~root=Exp)
    |> Test_Editing.perform(
         _,
         [
           Action.Move(End),
           ...List.init(String.length(after), ~f=_ =>
                Action.Move(Local(Left, ByChar))
              ),
         ],
       );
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
          /* The variable hides the livelit. */
          "let slider = 1 in let x : Int = ^sl¦",
        ],
      )
    }),
    test_case(
      "each kind of name is kept",
      `Quick,
      () => {
        let color = "type Color = + Red + Blue in ";
        let box = "type Box = + Boxed(Int) in ";
        List.iter(
          ~f=
            ((code, offered)) => {
              let kept = prefix_pruning_is_exact(code);
              if (!List.mem(kept, offered, ~equal=String.equal)) {
                fail(
                  code
                  ++ " does not offer "
                  ++ offered
                  ++ ", only: "
                  ++ String.concat(~sep=" ", kept),
                );
              };
            },
          [
            ("let number = 1 in let x : Int = nu¦", "number"),
            (
              "let foo : Int -> Int = fun x -> x in let y : Int = fo¦",
              "foo(",
            ),
            ("let mm = (`a b`=1) in let x : Int = mm¦", "mm.`a b`"),
            ("let x : Int = ^sl¦", "^slider"),
            (color ++ "let c : Color = Re¦", "Red"),
            (color ++ "let c : poly a -> Color = Re¦", "Red"),
            (color ++ "let c : [Color] = Re¦", "Red::"),
            (color ++ "let c : (Color, Int) = Re¦", "Red,"),
            (box ++ "let b : Box = Bo¦", "Boxed("),
            (box ++ "let b : [Box] = Bo¦", "Boxed( )::"),
            (box ++ "let b : (Box, Int) = Bo¦", "Boxed( ),"),
            (color ++ "let c : Col¦", "Color"),
            ("let x : Opt¦", "Option("),
            (color ++ "let f = fun Re¦ : Color -> 1 in f", "Red"),
            ("let nu¦ = 1 in number", "number"),
          ],
        );
      },
    ),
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

/* Statics names a type binder by its site (Typ.bind_tvar); completion offers
   the name as written, never with the site, which would not parse. */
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

let tests = [
  ("TyDi.Shadowed", shadowed_alias_tests),
  renamed_type_name_tests,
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
