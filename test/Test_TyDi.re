open Alcotest;
open Haz3lcore;
open Language;

/* Build a zipper with caret at the indicated position (¦),
 * compute statics, and return TyDi's suggestion buffer. */
let tydi_suggest = (code: string): option(string) => {
  open Util.OptUtil.Syntax;
  let actions = Test_Editing.mk(code);
  let z = Test_Editing.perform(Zipper.init(), actions);
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let ci = Indicated.ci_for_completion(z, info_map);
  let* z = TyDi.set_buffer(~ci, z);
  TyDi.get_unparsed_buffer(z);
};

let tydi_test = (~name, ~code, ~expect) =>
  test_case(name, `Quick, () =>
    check(option(string), name, expect, tydi_suggest(code))
  );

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
    tydi_test(
      ~name="List dot projection: prefix match",
      ~code="let xs : [(name=String, age=Int)] = [] in xs.na¦",
      ~expect=Some("me"),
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
  (",", Typ.temp(Prod([unk, unk]))),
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
  /* `{}` is the empty module on this branch (Modules II), so as a
     constant it is the empty signature, not the empty product. */
  ("{}", Typ.temp(Sig([]))),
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
      ~name="Qualified type: abstract type member completes",
      ~code=
        "module M : { type Thing; let x : Thing } = { type Thing = Int; let x = 1 } in let y : M.Th¦",
      ~expect=Some("ing"),
    ),
    tydi_test(
      ~name="Qualified type: value members are not type members",
      ~code="module M = { type T = Int; let xylo = 1 } in let y : M.xy¦",
      ~expect=None,
    ),
    tydi_test(
      ~name="Qualified type: dot label no match",
      ~code="module Mod = { type MyType = Int } in let x : Mod.Z¦",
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
    /* label_sort=true suppresses even when cls is not Label */
    tydi_test(
      ~name="Dot position: non-matching label prefix",
      ~code="let m : (abc=Int) = (abc=1) in let xyz = 1 in m.x¦",
      ~expect=None /* "xyz" suppressed because label_sort=true */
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
    /* Suggestions are sorted, so a leaked `aaa` would win over `val` */
    tydi_test(
      ~name="Qualified: sealed-away member is not suggested",
      ~code=
        "module Mm : {let val : Int} = {let val = 1; let aaa = 2} in let n : Int = Mm¦",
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

/* named_fields closes a signature's members in one pass. It must give what
   the per-member Typ.sig_project_value it replaced gave: same labels, same
   order, the same type for each (up to ids). Checked on the builtin modules,
   where the one pass matters, and on signatures with abstract members and a
   value declared twice. */
let named_fields_by_projection = (ctx, typ) =>
  switch (Typ.normalize(ctx, typ) |> Typ.term_of) {
  | Sig(items) =>
    Sig.members(items)
    |> Sig.dedup_last
    |> List.filter_map(~f=(m: Sig.member) =>
         switch (m) {
         | Val(label, _) =>
           Typ.sig_project_value(items, label)
           |> Option.map(~f=ty => (label, ty))
         | TypeManifest(_)
         | TypeAbstract(_) => None
         })
  | _ => TyDiCtx.named_fields(ctx, typ)
  };

let same_fields = (what, ctx, typ) => {
  let got = TyDiCtx.named_fields(ctx, typ);
  let want = named_fields_by_projection(ctx, typ);
  check(
    list(string),
    what ++ ": labels",
    List.map(want, ~f=fst),
    List.map(got, ~f=fst),
  );
  List.iter2_exn(want, got, ~f=((label, w), (_, g)) =>
      check(bool, what ++ "." ++ label, true, Typ.equal(w, g)));
  List.length(got);
};

let named_fields_tests = (
  "TyDi.NamedFields",
  [
    test_case(
      "builtin modules: one pass is the projection",
      `Quick,
      () => {
        let ctx = Builtins.ctx_init(Some(Int));
        List.iter(["Html", "Attr", "Cmd", "Sub"], ~f=name =>
            switch (Ctx.lookup_var(ctx, name)) {
            | Some({typ, _}) =>
              check(
                bool,
                name ++ " has members",
                true,
                same_fields(name, ctx, typ) > 0,
              )
            | None => fail("no builtin " ++ name)
            });
      },
    ),
    test_case(
      "abstract members and a repeated value",
      `Quick,
      () => {
        let sig_of = code => {
          let actions = Test_Editing.mk(code ++ "¦");
          let z = Test_Editing.perform(Zipper.init(), actions);
          let MakeTerm.{term, _} = MakeTerm.from_zip_for_sem(z, ~root=Exp);
          let (info_map, _) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
          switch (Indicated.ci_for_completion(z, info_map)) {
          | Some(ci) =>
            let ctx = Info.ctx_of(ci);
            switch (Ctx.lookup_var(ctx, "m")) {
            | Some({typ, _}) => (ctx, typ)
            | None => fail("no m in " ++ code)
            };
          | None => fail("no completion point in " ++ code)
          };
        };
        List.iter([
            "let m : { type T; type U = [T]; let x : T; let y : U -> T; let x : U } = ? in m",
            "let m = { type T = Int; type U = (T, T); let a : U = (1, 2); let b = fun (u : U) -> 3 } in m",
          ], ~f=code => {
            let (ctx, typ) = sig_of(code);
            check(
              bool,
              code ++ " has members",
              true,
              same_fields(code, ctx, typ) > 0,
            );
          });
      },
    ),
  ],
);

/* TyDiCtx.named_fields_cached reuses a module's fields across keystrokes
   only while every name they were computed from resolves as it did. */
let ctx_at = code => {
  let actions = Test_Editing.mk(code);
  let z = Test_Editing.perform(Zipper.init(), actions);
  let MakeTerm.{term, _} = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (Indicated.ci_for_completion(z, info_map)) {
  | Some(ci) => Info.ctx_of(ci)
  | None => fail("no completion point in " ++ code)
  };
};

let html_typ = () =>
  switch (Ctx.lookup_var(Builtins.ctx_init(Some(Int)), "Html")) {
  | Some({typ, _}) => typ
  | None => fail("no builtin Html")
  };

let same_as_uncached = (what, ctx, typ) => {
  let got = TyDiCtx.named_fields_cached(ctx, typ);
  let want = TyDiCtx.named_fields(ctx, typ);
  check(
    list(string),
    what ++ ": labels",
    List.map(want, ~f=fst),
    List.map(got, ~f=fst),
  );
  List.iter2_exn(want, got, ~f=((l, w), (_, g)) =>
      check(bool, what ++ "." ++ l, true, Typ.equal(w, g)));
};

let fields_equal = (a, b) =>
  List.length(a) == List.length(b)
  && List.for_all2_exn(a, b, ~f=((la, ta), (lb, tb)) => la == lb && Typ.equal(ta, tb));

let fields_cache_tests = (
  "TyDi.FieldsCache",
  [
    test_case(
      "reused on the next keystroke",
      `Quick,
      () => {
        TyDiCtx.fields_cache := [];
        let typ = html_typ();
        let a = ctx_at("let a = 1 in let x = Ht¦");
        let b = ctx_at("let a = 1 in let bb = 2 in let x = Htm¦");
        ignore(TyDiCtx.named_fields_cached(a, typ));
        let hits = TyDiCtx.fields_cache_hits^;
        same_as_uncached("second keystroke", b, typ);
        check(int, "one reuse", hits + 1, TyDiCtx.fields_cache_hits^);
      },
    ),
    test_case(
      "shadowing Attr recomputes",
      `Quick,
      () => {
        TyDiCtx.fields_cache := [];
        let typ = html_typ();
        let plain = ctx_at("let x = Ht¦");
        let shadowed =
          ctx_at("module Attr = { type T = Int } in let x = Ht¦");
        ignore(TyDiCtx.named_fields_cached(plain, typ));
        let hits = TyDiCtx.fields_cache_hits^;
        same_as_uncached("Attr shadowed", shadowed, typ);
        check(int, "no reuse", hits, TyDiCtx.fields_cache_hits^);
        /* The control: shadowing Attr does change Html's fields, so a
           reused answer would have been wrong, not merely redundant. */
        check(
          bool,
          "the answer differs",
          false,
          fields_equal(
            TyDiCtx.named_fields(plain, typ),
            TyDiCtx.named_fields(shadowed, typ),
          ),
        );
      },
    ),
    test_case(
      "shadowing HTML recomputes",
      `Quick,
      () => {
        TyDiCtx.fields_cache := [];
        let typ = html_typ();
        ignore(TyDiCtx.named_fields_cached(ctx_at("let x = Ht¦"), typ));
        /* Html's fields are computed from HTML (with Attr, Sub, SpliceRef
           and T), so shadowing it is a miss. */
        let hits = TyDiCtx.fields_cache_hits^;
        same_as_uncached(
          "HTML shadowed",
          ctx_at("type HTML = Int in let x = Ht¦"),
          typ,
        );
        check(int, "no reuse", hits, TyDiCtx.fields_cache_hits^);
      },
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

let tests = [
  renamed_type_name_tests,
  dot_label_tests,
  variable_tests,
  constructor_tests,
  operand_tests,
  leading_form_tests,
  operator_tests,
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
