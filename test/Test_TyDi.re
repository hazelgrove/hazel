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

/* A long program that is typed key by key takes most of a second. This one is
   there at once, with the caret where typing leaves it. */
let loaded_with_ci = (code: string): (Zipper.t, option(Info.t)) => {
  let z = Test_Editing.parse_zipper(code);
  (z, ci_at_caret(z));
};

let suggestion = ((z, ci)): option(string) => {
  open Util.OptUtil.Syntax;
  let* z = TyDi.set_buffer(~ci, z);
  TyDi.get_unparsed_buffer(z);
};

let tydi_suggest = (~with_ci=typed_with_ci, code: string) =>
  suggestion(with_ci(code));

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
let tydi_loaded_test = (~name, ~code, ~expect) =>
  test_case(name, `Quick, () =>
    check(
      option(string),
      name,
      expect,
      tydi_suggest(~with_ci=loaded_with_ci, code),
    )
  );

/* What xyz means by T is Bool, though T is redefined before the caret. */
let shadowed_alias_tests = {
  let ci_when_loaded = code => snd(loaded_with_ci(code));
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
          TyDiCtx.suggest_variable(~lookahead=true, ci)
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
      ~name="Labeled tuple: 1-char dot label stays below min_prefix_len",
      ~code="let m : (length=Int) = (length=5) in m.l¦",
      ~expect=None,
    ),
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
  ],
);

let variable_tests = (
  "TyDi.Variables",
  [
    test_case("Short and expanded headers make the same offers", `Quick, () =>
      List.iter(
        [
          (
            "let id@<elem>(x : el¦) = x in id",
            "let id = typfun elem -> fun (x : el¦) -> x in id",
            "em",
          ),
          (
            "module F@<elem>(X:{let value:elem}) = X.va¦ in F",
            "module F = typfun elem -> fun (x:{let value:elem}) -> x.va¦ in F",
            "lue",
          ),
          (
            "module F@<a>(X:a) = { type Ticket = a } in let t:F@<Int>(1).Ti¦",
            "module F = typfun a -> fun (x:a) -> { type Ticket = a } in let t:F@<Int>(1).Ti¦",
            "cket",
          ),
        ],
        ~f=((short, long, tail)) =>
        List.iter([short, long], ~f=code =>
          check(
            option(string),
            code,
            Some(tail),
            tydi_suggest(~with_ci=loaded_with_ci, code),
          )
        )
      )
    ),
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
    /* One letter is completed to a delimiter that is expected, not to a name,
     * and not where it is a name itself. */
    tydi_test(
      ~name="One letter: the delimiter that is missing",
      ~code="let x = 1 i¦",
      ~expect=Some("n"),
    ),
    tydi_test(
      ~name="One letter: no names",
      ~code="let xy = 1 in x¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="One letter: a variable where a delimiter is missing",
      ~code="let i = 1 in let x = i¦",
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

/* Replace a written type by a fresh chain of aliases in a partial program. */
let alias_programs = {
  let program = ((depth, list, width, (poly, flag, site))) => {
    let (atom, definition, prefix, suffix) =
      flag
        ? ("Bool", "let myflag = true in ", "myf", "lag")
        : ("Int", "let myint = 1 in ", "myi", "nt");
    let binder = poly ? "poly a -> " : "";
    let ty =
      list
        ? "[" ++ atom ++ "]"
        : "("
          ++ String.concat(~sep=", ", List.init(width, ~f=_ => atom))
          ++ ")";
    let expected =
      suffix
      ++ (
        list
          ? "::" : List.nth_exn([",", ", ,", ", , ,", ", , , ,"], width - 2)
      );
    let (intro, ty, body, expected) =
      switch (site) {
      | `Value => (
          "",
          ty,
          (
            ty =>
              definition
              ++ "let result : "
              ++ binder
              ++ ty
              ++ " = "
              ++ prefix
              ++ "¦"
          ),
          expected,
        )
      | `Function => (
          "",
          atom ++ " -> Bool",
          (
            ty =>
              "let isPos : " ++ ty ++ " = fun n -> true in let b : Bool = isP¦"
          ),
          "os(",
        )
      | `Pattern => (
          "type O = +Nada +Uno(" ++ atom ++ ") in ",
          "[O]",
          (ty => "fun xs : " ++ ty ++ " -> case xs | Na¦"),
          "da::",
        )
      };
    let rec chain = (n, ty) =>
      if (n == 0) {
        body(ty);
      } else {
        let name = "Alias" ++ Int.to_string(n);
        "type " ++ name ++ " = " ++ ty ++ " in " ++ chain(n - 1, name);
      };
    (
      intro ++ body(ty),
      intro ++ "type Alias1 = Bool in " ++ chain(depth, ty),
      expected,
    );
  };
  QCheck.make(
    ~print=((_, named, _)) => named,
    QCheck.Gen.(
      map(
        program,
        quad(
          int_range(1, 5),
          bool,
          int_range(2, 5),
          triple(
            bool,
            bool,
            Programs.pick([`Value, `Value, `Function, `Pattern]),
          ),
        ),
      )
    ),
  );
};

/* Naming the type of a value, function or pattern must preserve the nonempty offer. */
let alias_preserves_offer = ((direct, named, expected)) => {
  let suggest = tydi_suggest(~with_ci=loaded_with_ci);
  let offer = suggest(direct);
  Option.equal(String.equal, Some(expected), offer)
  && Option.equal(String.equal, offer, suggest(named));
};

/* Function and list types reached through a type alias are still function
 * and list types: a Pred-typed function is applicable where Bool is
 * expected, and an L-typed definition takes a cons lookahead. */
let alias_tests = (
  "TyDi.Aliases",
  [
    /* a guard, not a regression test: bound_qualified_aps fully normalizes
       the record type, which already expands the field's alias */
    tydi_loaded_test(
      ~name="Function field through an alias: suggests qualified application",
      ~code=
        "type F = Int -> Int in let mm : (double=F) = (double=fun n -> n * 2) in let x : Int = mm¦",
      ~expect=Some(".double("),
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=100,
      "alias preserves offer",
      alias_programs,
      alias_preserves_offer,
    ),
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
    test_case(
      "completion reads the expectation in its type context",
      `Quick,
      () => {
        /* Keep both candidates visible. Only the expectation knows R is Int. */
        let with_ci = code => {
          let (z, ci) = loaded_with_ci(code);
          switch (ci) {
          | Some(InfoExp(e)) =>
            let r = Option.value_exn(Typ.var_of(e.ana));
            let typ_ctx =
              Ctx.extend_alias(e.typ_ctx, r, Id.mk(), Typ.fresh(Atom(Int)));
            let data =
              Info.InfoExp({
                ...e,
                typ_ctx,
              });
            (z, Some(data));
          | _ => fail("expected expression at caret")
          };
        };
        check(
          option(string),
          "prefer track to true",
          Some("ack"),
          tydi_suggest(
            ~with_ci,
            "type R = ? in let track = 1 in let x : R = tr¦",
          ),
        );
      },
    ),
    tydi_loaded_test(
      ~name="An unknown expectation by name still offers true before track",
      ~code="type R = ? in let track = 1 in let x : R = tr¦",
      ~expect=Some("ue"),
    ),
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
  ("{}", Typ.temp(Sig(Closed(ClosedSig.of_items([]))))),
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
    /* "{" (module literal) is deliberately untyped: its minimal-form
     * type, Prod([]), is inconsistent with the instances it builds */
    Alcotest.test_case("module-literal { has no entry", `Quick, () =>
      absent(of_leading_delim, "{ ")
    ),
    Alcotest.test_case("deliberately_untyped stays minimal", `Quick, () =>
      Alcotest.check(
        Alcotest.list(Alcotest.string),
        "deliberately_untyped",
        ["=", "{ "],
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
      ~name="A hidden type of the result of a call",
      ~code="let make : Int -> { type Ticket } = ? in let t : make(1).Ti¦",
      ~expect=Some("cket"),
    ),
    tydi_loaded_test(
      ~name="A type in a submodule of an instantiated module",
      ~code=
        "let m : poly a -> { module Inner : { type Item = a } } = ? in let t : m@<Int>.Inner.It¦",
      ~expect=Some("em"),
    ),
    tydi_test(
      ~name="A value of an instantiated module",
      ~code="let m : poly a -> { let push : a -> a } = ? in m@<Int>.pu¦",
      ~expect=Some("sh"),
    ),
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
      ~name="Signature item: type",
      ~code="module M : { ty¦ } = ? in M",
      ~expect=Some("pe "),
    ),
    tydi_test(
      ~name="Signature item: let",
      ~code="module M : { type T = Int; le¦ } = ? in M",
      ~expect=Some("t "),
    ),
    tydi_test(
      ~name="Signature item: module",
      ~code="module M : { mod¦ } = ? in M",
      ~expect=Some("ule "),
    ),
    tydi_test(
      ~name="A module offers its hidden type",
      ~code="module M : { type MyType } = ? in let x : M.My¦",
      ~expect=Some("Type"),
    ),
    tydi_test(
      ~name="A second name offers the hidden type function",
      ~code="module M : { type MyType(a) } = ? in module N=M in let x : N.My¦",
      ~expect=Some("Type("),
    ),
    tydi_test(
      ~name="A signature alone cannot supply its hidden type",
      ~code="type S = { type MyType } in let x : S..My¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="A signature alone cannot supply a dependent equation",
      ~code="type S = { type T; type MyType=[T] } in let x : S..My¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="A signature still offers an independent definition",
      ~code="type S = { type T; type MyType=Int } in let x : S..My¦",
      ~expect=Some("Type"),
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
      ~name="Qualified type: value members are not type members",
      ~code="module M = { type T = Int; let xylo = 1 } in let y : M.xy¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Qualified type: through a second name of the module",
      ~code=
        "module Mod = { type MyType = Int } in module N = Mod in let x : N.My¦",
      ~expect=Some("Type"),
    ),
    tydi_test(
      ~name="Qualified type: one that the signature leaves out",
      ~code=
        "module Mod : { type T = Int } = { type T = Int; type MyType = Int } in let x : Mod.My¦",
      ~expect=None,
    ),
    tydi_accept_test(
      ~name="A type path through a submodule takes its next dot",
      ~code=
        "module M = { module Inner = { type Letter = Int } } in let x : M.In¦",
      ~expect=
        Some(
          "module M = { module Inner = { type Letter = Int } } in let x : M.Inner.¦?",
        ),
    ),
    tydi_test(
      ~name="A module bound by let is also a type path prefix",
      ~code="let m = { let inner = { type Letter = Int } } in let x : m.inn¦",
      ~expect=Some("er."),
    ),
    tydi_test(
      ~name="No second dot when editing a path that continues",
      ~code=
        "module M = { module Inner = { type Letter = Int } } in let x : M.In¦.Letter",
      ~expect=Some("ner"),
    ),
    tydi_test(
      ~name="A type and a submodule share a name, prefer the type",
      ~code=
        "module M = { type Inner = Int; module Inner = {} } in let x : M.In¦",
      ~expect=Some("ner"),
    ),
    tydi_test(
      ~name="An omitted submodule cannot continue the path",
      ~code=
        "module M : { type T = Int } = { type T = Int; module Inner = {} } in let x : M.In¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Qualified type: one of a sub-module",
      ~code=
        "module P = { module Mod = { type MyType = Int } } in let x : P.Mod.My¦",
      ~expect=Some("Type"),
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
    tydi_loaded_test(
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
  ],
);

let suppression_tests = (
  "TyDi.Suppression",
  [
    tydi_test(
      ~name="An exported constructor with a payload takes an argument",
      ~code="module Shape = { type T = + Circle(Int) + Dot } in Shape.Ci¦",
      ~expect=Some("rcle("),
    ),
    tydi_loaded_test(
      ~name="A constructor in a pattern through a second name",
      ~code=
        "module Shape = { type T = + Circle(Int) + Dot } in module S=Shape in case S.Dot | S.Do¦ => 1 end",
      ~expect=Some("t"),
    ),
    tydi_test(
      ~name="A hidden constructor has no completion",
      ~code=
        "module Shape : { type T } = { type T = + Circle(Int) + Dot } in Shape.Ci¦",
      ~expect=None,
    ),
    /* In dot position, only dot_labels are suggested, not context variables */
    tydi_test(
      ~name="Dot position suppresses general suggestions",
      ~code="let m : (x=Int) = (x=1) in let ab = 1 in m.a¦",
      ~expect=None /* "ab" from context is suppressed */
    ),
    tydi_test(
      ~name="Dot position: a member that the signature leaves out",
      ~code=
        "module M : { let x : Int } = { let abc = 1; let x = abc } in M.a¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Dot position: a member beside those left out, by a second name",
      ~code=
        "module M : { let abc : Int } = { let abd = 1; let abc = 2 } in module N = M in N.ab¦",
      ~expect=Some("c"),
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
    tydi_test(
      ~name="Qualified: value member of a module with a type member",
      ~code="let m = { type T = Int; let value = 1 } in m.va¦",
      ~expect=Some("lue"),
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
    tydi_loaded_test(
      ~name="An abstract field belongs to the suggested module",
      ~code=
        "module Mm : { type T; let value : T } = { type T = Int; let value = 1 } in let x : Mm.T = Mm¦",
      ~expect=Some(".value"),
    ),
    tydi_loaded_test(
      ~name="An abstract result belongs to the module even by a second name",
      ~code=
        "type S={type T; let make:Int -> T} in module Mm:S={type T=Int;let make=fun n -> n} in module Nn=Mm in let x:Mm.T=Nn¦",
      ~expect=Some(".make("),
    ),
    tydi_loaded_test(
      ~name="A new seal cannot supply a field of the old abstract type",
      ~code=
        "type S={type T; let value:T} in module Mm:S={type T=Int;let value=1} in module Nn:S=Mm in let x:Mm.T=Nn¦",
      ~expect=None,
    ),
    tydi_loaded_test(
      ~name="The representation stays hidden from completion",
      ~code=
        "module Mm : { type T; let value : T } = { type T = Int; let value = 1 } in let x : Int = Mm¦",
      ~expect=None,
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
      ~name="complete the dynamic type",
      ~code=
        "let x : " ++ String.drop_suffix(BaseAtom.dynamic_token, 1) ++ "¦",
      ~expect=Some(String.suffix(BaseAtom.dynamic_token, 1)),
    ),
    tydi_test(
      ~name="no suggestion at the dynamic type",
      ~code="let x : " ++ BaseAtom.dynamic_token ++ "¦",
      ~expect=None,
    ),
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
let completion_point = code => {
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
  | (Some(ci), Some(tok)) => (ci, z, tok)
  | _ => fail("no completion point in " ++ code)
  };
};

/* Matching before type checking gives the same suggestions, in order,
   including which can be offered after a single character. */
let same_suggestions = (ci, z, prefix, full) => {
  let kept = candidates =>
    List.filter_map(candidates, ~f=({ content, strategy }: TyDiSuggestion.t) =>
      String.is_prefix(content, ~prefix)
        ? Some((
            content,
            Poly.equal(strategy, TyDiSuggestion.Any(FromMissingShards)),
          ))
        : None
    );
  let early = TyDi.suggest(~prefix, ci, z);
  let expected = kept(full);
  check(
    list(pair(string, bool)),
    "suggestions for " ++ prefix,
    expected,
    kept(early),
  );
  (List.map(expected, ~f=fst), early);
};

let prefix_pruning_is_exact = code => {
  let (ci, z, prefix) = completion_point(code);
  let full = TyDi.suggest(ci, z);
  check(bool, "can draw a prefix", true, !List.is_empty(full));
  fst(same_suggestions(ci, z, prefix, full));
};

let math = "let math : (square=Int -> Int) = (square=fun n -> n * n) in let x : Int = ma¦";

let prefix_cases = [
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
  "let foo = 1 in let foo = false in let x : Int = fo¦",
  "let f : Int -> Int = fu¦",
  "let xs : [Int] = len¦",
  "let x : Bool = tr¦",
  "let x : +None +Some(Int) = So¦",
  "fun x : +None +Some(Int) -> case x | No¦",
  "let myfun = fun x -> x + 1 in let x : Int = my¦",
];

/* Draw a prefix from an actual suggestion, including its suffix if it
   has one. This tests the filter even where the typed token matches none. */
let from_suggestion = ((code, i, n)) => {
  let (ci, z, _) = completion_point(code);
  let full = TyDi.suggest(ci, z);
  let suggestion = List.nth_exn(full, i mod List.length(full)).content;
  let len = Util.Unicode.length(suggestion);
  let prefix = fst(Util.Unicode.split_nth(suggestion, 1 + n mod len));
  let (kept, _) = same_suggestions(ci, z, prefix, full);
  List.mem(kept, suggestion, ~equal=String.equal);
};

module ConstructorPruning = {
  open Test_TypForms;

  /* Only the resolved schemas in the editor context have builtin sites. */
  let builtins = Builtins.ctx_init(Some(Int));
  let constructors =
    List.filter_map(
      builtins.entries,
      ~f=
        fun
        | ConstructorEntry(entry) => Some(entry)
        /* Values, types and livelits are outside this filter. */
        | _ => None,
    );

  let expectations = () => {
    let bind = (ctx, x, kind) =>
      Typ.bind_tvar(ctx, ~name=name(x), tvar(x), kind);
    let (ctx, a, _) = bind(builtins, "a", Abstract);
    let (ctx, alias, _) =
      bind(ctx, "Choice", Singleton(t(Sum([variant("None", None)]))));
    let app = (x, arg) => t(TypParamAp(var(x), arg));
    (
      ctx,
      [
        ("Int", int_()),
        ("Bool", bool_()),
        ("Float", float_),
        ("String", string_),
        ("SInt", t(Atom(SInt))),
        ("Nat", t(Atom(Nat))),
        ("list", t(List(int_()))),
        ("product", tuple([int_(), bool_()])),
        ("arrow", arrow(int_(), bool_())),
        ("constructor arrow", arrow(int_(), app("Option", int_()))),
        (
          "shared sum",
          t(Sum([variant("None", None), variant("Some", Some(int_()))])),
        ),
        ("disjoint sum", t(Sum([variant("Unrelated", None)]))),
        (
          "sum with a hole",
          t(Sum([variant("Missing", None), BadEntry(unknown())])),
        ),
        ("alias", t(Var(alias))),
        ("type variable", t(Var(a))),
        ("unknown", unknown()),
        ("Html(Int)", app("Html", int_())),
        ("Attr(?)", app("Attr", unknown())),
        ("Option(String)", app("Option", string_)),
        (
          "recursive",
          t(Rec(tvar("r"), t(Sum([variant("Next", Some(var("r")))])))),
        ),
      ],
    );
  };

  /* Share the expected types and their filters, as one completion does. */
  let cases =
    lazy({
      let (ctx, types) = expectations();
      let prepare = ((label, ty)) => {
        let ty = Typ.resolve_vars(ctx, ty);
        (label, ty, TyDiCtx.For_testing.possible_constructor(ctx, ty));
      };
      (ctx, List.map(types, ~f=prepare));
    });

  /* Every builtin accepted bare or applied must pass the filter. Only a
     rejected name needs to pay for the unpruned statics checks. */
  let keeps_accepted = ({ name, typ, _ }: Ctx.var_entry) => {
    let (ctx, types) = Lazy.force(cases);
    let name = TyVar.written(name);
    List.iter(types, ~f=((label, ty, possible)) =>
      if (!possible(name, typ)) {
        List.iter([false, true], ~f=pattern =>
          if (TyDiCtx.For_testing.accepts(~pattern, ctx, name, ty)) {
            failf(
              "pruned accepted %s constructor %s at %s",
              pattern ? "pattern" : "expression",
              name,
              label,
            );
          }
        );
      }
    );
  };

  let tests = (
    "TyDi.ConstructorPruning",
    [
      test_case(
        "the filter rejects builtin constructors at Int",
        `Quick,
        () => {
          let possible =
            TyDiCtx.For_testing.possible_constructor(builtins, int_());
          check(
            bool,
            "prunes a resolved schema",
            true,
            List.exists(constructors, ~f=({ name, typ, _ }: Ctx.var_entry) =>
              !possible(TyVar.written(name), typ)
            ),
          );
        },
      ),
    ]
    @ List.map(constructors, ~f=(entry: Ctx.var_entry) =>
        test_case(
          "keeps accepted uses of " ++ TyVar.written(entry.name), `Quick, () =>
          keeps_accepted(entry)
        )
      ),
  );
};

let prefix_pruning_tests = (
  "TyDi.PrefixPruning",
  /* A case for each program: together they take too long for a quick test. */
  List.map(
    ~f=
      code =>
        test_case("the same with and without: " ++ code, `Quick, () =>
          ignore(prefix_pruning_is_exact(code))
        ),
    [
      "let mm : (empty=String) = (empty=\"\") in let x : String = mm¦",
      "let mm : (double=Int -> Int) = (double=fun n -> n * 2) in let x : Int = mm¦",
      math,
      "true && On¦",
      "1 + On¦",
      "On¦",
      "St¦",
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
  @ {
    let color = "type Color = + Red + Blue in ";
    let box = "type Box = + Boxed(Int) in ";
    List.map(
      ~f=
        ((code, offered)) =>
          test_case(
            "kept: " ++ offered ++ " in " ++ code,
            `Quick,
            () => {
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
          ),
      [
        ("let number = 1 in let x : Int = nu¦", "number"),
        ("let foo : Int -> Int = fun x -> x in let y : Int = fo¦", "foo("),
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
        /* Filtering suggestions by My must leave S available for
           checking the module, even after its name is shadowed. */
        (
          "type S={type T=Int} in module MyMod:S={type T=Int} in type S=Int in let z:My¦.T=1 in z",
          "MyMod",
        ),
        ("let x : Opt¦", "Option("),
        (color ++ "let f = fun Re¦ : Color -> 1 in f", "Red"),
        ("let nu¦ = 1 in number", "number"),
      ],
    );
  }
  @ [
    test_case(
      "no unrelated names or forms for a number",
      `Quick,
      () => {
        let (ci, z, tok) = completion_point("12¦");
        let (kept, early) =
          same_suggestions(ci, z, tok, TyDi.suggest(ci, z));
        check(
          int,
          "no unrelated candidates",
          List.length(kept),
          List.length(early),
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
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=20,
      "a prefix of an offered suggestion keeps every matching suggestion",
      QCheck.(
        triple(oneof_list(prefix_cases), int_bound(100000), nat_small)
      ),
      from_suggestion,
    ),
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

/* Fast typing (faster than the 225ms statics debounce): edits run calculate
   with StaticsMode.Defer (old statics), then RefreshStatics runs calculate
   with is_edited=false and StaticsMode.Force (new statics). */
type step =
  | Statics_arrive
  | Undo
  | Do(list(Action.t));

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
    Token.to_list(s)
    |> List.fold_left(~init=m, ~f=(m, ch) =>
         step(~statics_mode=Defer, Perform(Insert(ch)), m)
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
  /* Statics may arrive after each edit or only after the last: the program,
     the caret and the suggestion come out the same, and are drawn. */
  let when_statics_arrive_does_not_matter = {
    let typed = s =>
      Do(
        List.map(String.to_list(s), ~f=c =>
          Action.Insert(String.of_char(c))
        ),
      );
    let act = a => Do([a]);
    /* Mostly the start of a name, where there is something to complete. */
    let steps =
      [Statics_arrive, Undo, act(Unselect), act(Buffer(Clear))]
      @ List.map(["g", "ge", " ge", " Ge", ".ea", " + ", "("], ~f=typed)
      @ List.concat_map([Util.Direction.Left, Right], ~f=dir =>
          [
            act(Move(Local(dir, ByChar))),
            act(Destruct(Local(dir, ByChar))),
          ]
        );
    let show =
      fun
      | Statics_arrive => "statics arrive"
      | Undo => "undo"
      | Do(actions) =>
        String.concat(~sep=" ", List.map(actions, ~f=Action.show));
    /* A refresh consumes the request even if the visible offer is unchanged. */
    let observe =
        ({ state: { zipper, _ }, syntax, pending_edit, _ }: Editor.Model.t) => {
      if (!Poly.equal(pending_edit, `Idle)) {
        QCheck.Test.fail_report("Completion request survived fresh statics");
      };
      let text = Printer.of_segment(~holes="?", ~refractors=[]);
      (
        text(Zipper.unselect_and_zip(~erase_buffer=true, zipper)),
        Zipper.Caret.point(syntax.measured, zipper),
        TyDi.get_unparsed_buffer(zipper),
        text(syntax.segment),
      );
    };
    /* At the edge, dismissing a pending or visible offer can succeed
       without motion. Compare the caret after every move and require
       dismissal even when there was no room to move. */
    let after_move = (editor: Editor.Model.t) => {
      let zipper = editor.state.zipper;
      if (!Poly.equal(editor.pending_edit, `Idle)
          || Option.is_some(TyDi.get_unparsed_buffer(zipper))) {
        QCheck.Test.fail_report("Move did not dismiss completion");
      };
      `Caret(Zipper.Caret.point(editor.syntax.measured, zipper));
    };
    /* In a mode that starts at [start]: [perform] does an action and [edited]
       recalculates after an edit, both without new statics; [refresh] brings
       them. */
    let replay =
        (
          ~start,
          ~perform,
          ~edited,
          ~refresh,
          ~editor_of,
          ~observe_model,
          (program, n, steps),
          ~at_once,
        ) => {
      let arrive = m => at_once ? refresh(m) : m;
      let outcomes = ref([]);
      let record = outcome => outcomes := [outcome, ...outcomes^];
      /* As History does: the models before each historic action. */
      let act = ((m, past), action) =>
        switch (perform(action, m)) {
        | m' =>
          switch (action) {
          | Action.Move(_) => record(after_move(editor_of(m')))
          | _ => record(`Accepted)
          };
          (arrive(m'), Action.is_historic(action) ? [m, ...past] : past);
        | exception (Action.Failure.Exception(Cant_move)) =>
          record(after_move(editor_of(m)));
          (m, past);
        | exception (Action.Failure.Exception(reason)) =>
          record(`Refused(reason));
          (m, past);
        };
      let (m, _) =
        List.fold(
          [typed(String.prefix(program, n)), ...steps],
          ~init=(start, []),
          ~f=((m, past)) =>
          fun
          | Statics_arrive => (refresh(m), past)
          | Undo =>
            switch (past) {
            | [] => (m, [])
            | [m, ...past] => (arrive(edited(m)), past)
            }
          | Do(actions) => List.fold(actions, ~init=(m, past), ~f=act)
        );
      (observe_model(refresh(m)), outcomes^);
    };
    /* The same edits and movements give the same text, caret, completion
       and rendered segment whether statics run per key or after the burst. */
    let timing_independent = (where, replay, case) =>
      Poly.equal(replay(case, ~at_once=true), replay(case, ~at_once=false))
      || QCheck.Test.fail_report(
           "Completion depends on typing speed " ++ where,
         );
    let in_an_editor =
      replay(
        ~start=mk_cws(),
        ~perform=a => step(~statics_mode=Defer, Perform(a)),
        ~edited=calc(~is_edited=true, ~statics_mode=Defer),
        ~refresh=refresh_statics,
        ~editor_of=m => m.editor,
        ~observe_model=m => observe(m.editor),
      );
    let in_an_exercise =
      lazy({
        let calc =
          CodeExerciseMode.Update.calculate(
            ~settings=core_settings,
            ~autoprobe_mode=AutoProbe.Off,
            ~schedule_action=_ =>
            ()
          );
        let step = (action, m) => {
          let u =
            CodeExerciseMode.Update.update(
              ~settings=web_settings,
              ~schedule_action=_ => (),
              action,
              m,
            );
          calc(~is_edited=u.is_edit, u.model);
        };
        let start =
          CodeExerciseMode.Model.of_spec(
            ~settings=core_settings,
            ~instructor_mode=false,
            CodeExercise.blank_spec(
              ~title="",
              ~module_name="",
              ~point_distribution={
                test_validation: 0,
                mutation_testing: 0,
                impl_grading: 0,
              },
              ~required_tests=0,
              ~provided_tests=0,
              ~num_wrong_impls=0,
            ),
          );
        replay(
          ~start,
          ~perform=a => step(Editor(YourImpl, MainEditor(Perform(a)))),
          ~edited=calc(~is_edited=true),
          ~refresh=step(RefreshStatics),
          ~editor_of=m => m.editors.your_impl,
          ~observe_model=
            m =>
              (
                observe(m.editors.your_impl),
                observe(m.cells.user_impl.editor.editor),
              ),
        );
      });
    let holds = case =>
      Fun.protect(~finally=clear_debounce_timer, () =>
        timing_independent("in an editor", in_an_editor, case)
        && (
          QuickAndSlow.is_quick_run
          || timing_independent(
               "in an exercise",
               Lazy.force(in_an_exercise),
               case,
             )
        )
      );
    let undone = (name, away) =>
      test_case("Undo to a completion " ++ name, `Slow, () =>
        ignore(
          holds((
            "let geo = 1 in ge",
            17,
            List.map(away, ~f=act) @ [typed("o"), Undo],
          )),
        )
      );
    /* The quick draw always stops one letter short of a local binding.
       The full run also varies the edit history, position and surrounding form. */
    let short =
      QCheck.make(
        ~print=((s, _, _)) => s,
        QCheck.Gen.(
          map(
            name => {
              let s = "let " ++ name ++ " = 1 in " ++ String.prefix(name, 2);
              (s, String.length(s), []);
            },
            string_size(~gen=char_range('a', 'z'), return(3)),
          )
        ),
      );
    let histories =
      Test_Editing.arb_edits(
        ~show,
        ~shrink=xs => QCheck.Shrink.list(xs),
        ~most=5,
        ~place=
          s =>
            QCheck.Gen.(
              oneof([
                int_bound(String.length(s)),
                return(String.length(s) - 1),
              ])
            ),
        QCheck.Gen.oneof_list(steps),
        [
          "let geo = 1 in geo + geo",
          "let geo = fun gem -> gem in geo(1)",
          "case Some(1) | Some(geo) => geo | None => 0 end",
          "type Geo = + Leaf + Node(Int) in Leaf",
          "let geo : (east=Int, west=Int) = (east=1, west=2) in geo.east",
          "module Geo = {let east = 1} in Geo.east",
          "if true then false else true",
          "let s : String = String.concat in s",
        ],
      );
    [
      undone("dismissed by Escape", [Unselect]),
      undone(
        "that the caret had left",
        [Move(Local(Left, ByChar)), Move(Local(Right, ByChar))],
      ),
    ]
    @ QuickAndSlow.law(
        ~quick=1,
        ~parts=16,
        ~slow_cases=histories,
        ~count=120,
        "Typing speed preserves the program, caret and offer",
        short,
        holds,
      );
  };
  /* What the syntax expects does not depend on statics: the start of a
     delimiter that a form still lacks is offered its rest before they arrive
     and after. Every form with such a delimiter, and every start of it, also as
     the name of a variable, with derivation forms in their quotes. */
  let statics_keep_an_expected_delimiter = {
    let child: Sort.t => string =
      fun
      | Exp => "1"
      | Typ => "Int"
      | TPat => "T"
      | Rul => "| x => 1"
      /* a name fits in every other sort */
      | _ => "x";
    let before_a = (family: Form.family, sort: Sort.t) =>
      switch (sort) {
      | Typ => "let x : "
      | Rul => "case 1 "
      | Mod => "module M = {"
      | Drv(Exp) =>
        Form.equal_family(family, Rule) ? "of_jdmt case 1 " : "of_jdmt "
      | Drv(Typ) => "of_alfa_typ "
      /* forms of the other sorts can begin a program */
      | _ => ""
      };
    let starts = ((family, { label, mold, _ }): (Form.family, Form.def)) =>
      List.concat_mapi(label, ~f=(i, delimiter) =>
        List.init(
          i == 0 ? 0 : String.length(delimiter) - 1,
          ~f=n => {
            let start = String.prefix(delimiter, n + 1);
            let form =
              List.map2_exn(
                List.take(label, i), List.take(mold.in_, i), ~f=(d, sort) =>
                d ++ " " ++ child(sort) ++ " "
              );
            let program =
              before_a(family, mold.out) ++ String.concat(form) ++ start;
            let rest = String.drop_prefix(delimiter, n + 1);
            [(program, rest)]
            @ (
              Token.is_var(start)
                ? [("let " ++ start ++ " = 1 in " ++ program, rest)] : []
            );
          },
        )
        |> List.concat
      );
    /* Refreshing types must preserve the suffix required by the syntax. */
    let keeps_suffix = ((program, rest)) => {
      let typed = type_fast(program, mk_cws());
      List.for_all([typed, refresh_statics(typed)], ~f=m =>
        Option.equal(String.equal, buffer_of(m), Some(rest))
      );
    };
    QuickAndSlow.law(
      ~quick=3,
      ~count=200,
      "The rest of an expected delimiter is offered whatever statics say",
      QCheck.make(
        ~print=fst,
        QCheck.Gen.oneof_list(
          Form.forms
          |> List.concat_map(~f=starts)
          |> List.dedup_and_sort(~compare=Poly.compare),
        ),
      ),
      keeps_suffix,
    );
  };
  /* Statics know geo; then the binding is renamed and "e" typed
     after the "g", all before statics catch up. */
  let rename_geo = suffix => {
    clear_debounce_timer();
    let move = (dir, m) =>
      Fn.apply_n_times(
        ~n=String.length(" = 1 in g"),
        step(~statics_mode=Normal, Perform(Move(Local(dir, ByChar)))),
        m,
      );
    mk_cws()
    |> type_fast("let geo = 1 in g")
    |> refresh_statics
    |> move(Left)
    |> (
      m => {
        /* The following caret moves are Normal. Keep the rename's
           debounce pending until the explicit refresh. */
        let statics_mode =
          CodeWithStatics.StaticsDebounce.consume(
            ~is_edited=true, ~schedule_refresh=() =>
            ()
          );
        if (!StaticsMode.equal(statics_mode, Defer)) {
          QCheck.Test.fail_report("rename must start with pending statics");
        };
        step(~statics_mode, Perform(Destruct(Local(Left, ByChar))), m);
      }
    )
    |> type_fast(suffix)
    |> move(Right)
    |> type_fast("e");
  };

  /* After a rename the next refresh replaces the stale offer by the new
     suffix, or withdraws it if the name is complete. */
  let rename_refreshes_offer = suffix => {
    let before = rename_geo(suffix);
    let after = refresh_statics(before);
    let expected = String.is_empty(suffix) ? None : Some(suffix);
    let text = "let ge" ++ suffix ++ " = 1 in ge";
    String.equal(program_of(before), text)
    && String.equal(program_of(after), text)
    && Option.equal(String.equal, buffer_of(before), Some("o"))
    && Option.equal(String.equal, buffer_of(after), expected);
  };
  let suffixes = {
    open QCheck.Gen;
    let+ letters = list_size(0 -- 3, MenhirParser.AST.gen_ident);
    String.concat(letters);
  };
  let rename_law =
    QuickAndSlow.law(
      ~quick=2,
      ~count=60,
      "late statics replace or withdraw the old name after a rename",
      QCheck.make(~print=s => "ge" ++ s, suffixes),
      suffix =>
      Fun.protect(~finally=clear_debounce_timer, () =>
        rename_refreshes_offer(suffix)
      )
    );
  (
    "TyDi.FastTyping",
    when_statics_arrive_does_not_matter
    @ rename_law
    @ statics_keep_an_expected_delimiter
    @ [
      test_case(
        "an operator is offered as the start of a delimiter only where one is expected",
        `Quick,
        () =>
        List.iter(
          [
            ("case 1 | x =", Some(">")),
            ("fun x -", Some(">")),
            ("1 =", None),
            ("1 -", None),
          ],
          ~f=((program, offered)) => {
            let typed = type_fast(program, mk_cws());
            let check = check(option(string));
            check(program ++ ", old statics", offered, buffer_of(typed));
            check(
              program ++ ", new statics",
              offered,
              buffer_of(refresh_statics(typed)),
            );
          },
        )
      ),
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
        "Clear and Escape dismiss both pending and visible completions",
        `Quick,
        () => {
          /* The first character now gets statics even under Defer.
             Choose a local name introduced later in the same burst. */
          let pending = type_fast("let geo = 1 in ge", mk_cws());
          let visible = refresh_statics(pending);
          let check = check(option(string));
          check("before refresh", None, buffer_of(pending));
          check("after refresh", Some("o"), buffer_of(visible));
          List.iter(
            [Action.Buffer(Clear), Unselect],
            ~f=action => {
              let dismiss = step(~statics_mode=Defer, Perform(action));
              let name = Action.show(action);
              check(
                name ++ " cancels the retry",
                None,
                buffer_of(refresh_statics(dismiss(pending))),
              );
              let cleared = dismiss(visible);
              check(name ++ " clears the offer", None, buffer_of(cleared));
              check(
                name ++ " keeps it dismissed",
                None,
                buffer_of(refresh_statics(cleared)),
              );
            },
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
          /* After a space, on an exact match, and on a token too short. */
          let programs = [
            "let geo = 1 in geo + ",
            "let geo = 1 in geo",
            "let geo = 1 in g",
          ];
          List.iter(
            programs,
            ~f=program => {
              let before = mk_cws() |> type_fast(program);
              let after = refresh_statics(before);
              check(option(string), program, None, buffer_of(after));
              /* A rebuild zips a new segment. Not term_data: MakeTerm.go is
                 memoized and would return the same one. */
              check(
                bool,
                "segment reused: " ++ program,
                true,
                phys_equal(
                  before.editor.syntax.segment,
                  after.editor.syntax.segment,
                ),
              );
            },
          );
        },
      ),
      test_case(
        "A parsed LLM buffer is not replaced",
        `Quick,
        () => {
          let (z, ci) = typed_with_ci("let geo = 1 in ge¦");
          let set = z => Option.is_some(TyDi.set_buffer(~ci, z));
          let with_llm =
            Result.ok(Buffer.go(~root=Exp, ~ci, Set(LLM("1")), z));
          check(bool, "without it", true, set(z));
          check(
            option(bool),
            "with it",
            Some(false),
            Option.map(with_llm, ~f=set),
          );
        },
      ),
    ],
  );
};

/* A use under a local binding is private to it. A hole there can
   still be filled in later. */
let pattern_scopes = {
  open QCheck.Gen;
  let* name =
    oneof([
      pure("$hole"),
      pure("foo"),
      map(x => "$h" ++ x, MenhirParser.AST.gen_ident),
    ]);
  let* (before, after, suffix) =
    oneof_list([("let ", " = 1 in ", ""), ("case 1 | ", " => ", " end")]);
  let local = body => "(let " ++ name ++ " = 1 in " ++ body ++ ")";
  let+ uses =
    list_size(
      1 -- 4,
      oneof_list([name, "?", "1", local(name), local("?")]),
    );
  let body = String.concat(~sep=" + ", uses);
  let source =
    before ++ String.prefix(name, 2) ++ "¦" ++ after ++ body ++ suffix;
  (
    source,
    name,
    List.mem(uses, name, ~equal=String.equal),
    String.contains(body, '?'),
  );
};

/* The unfinished binder is unused precisely when its body contains no
   hole that could still be filled with its name. */
let warns_unless_hole = (name, has_hole, warnings) => {
  let expected =
    has_hole ? [] : [Warning.Pat(UnusedVar(String.prefix(name, 2)))];
  List.equal(Warning.equal_list_item, expected, warnings);
};

/* #2927. Only a free occurrence can supply the matching suffix, even for $hole. */
let offers_free_name = ((source, name, free, has_hole)) => {
  let point = loaded_with_ci(source);
  let expected = free ? Some(String.drop_prefix(name, 2)) : None;
  switch (snd(point)) {
  | Some(InfoPat({ co_ctx, warnings, _ })) =>
    Bool.equal(co_ctx.has_hole, has_hole)
    && warns_unless_hole(name, has_hole, warnings)
    && Option.equal(String.equal, expected, suggestion(point))
  | _ => QCheck.Test.fail_report("missing pattern context")
  };
};

let pattern_tests = (
  "TyDi.Pattern",
  QuickAndSlow.law(
    ~quick=7,
    ~count=200,
    "a pattern offers just the free name and tracks holes separately",
    QCheck.make(~print=((s, _, _, _)) => s, pattern_scopes),
    offers_free_name,
  ),
);

let tests = [
  fast_typing_tests,
  pattern_tests,
  ("TyDi.Shadowed", shadowed_alias_tests),
  renamed_type_name_tests,
  dot_label_tests,
  entry_label_tests,
  variable_tests,
  alias_tests,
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
  ConstructorPruning.tests,
  prefix_pruning_tests,
  recursive_call_tests,
  base_typ_suppression_tests,
  ci_sort_tests,
];
