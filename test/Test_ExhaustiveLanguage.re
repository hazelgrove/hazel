open Alcotest;
open Language;

/* Pins the behaviour of classifiers in the language library whose catch-all
   arms were replaced by explicit constructors. Each test walks every
   constructor the catch-all used to cover, so a behaviour change in the
   rewrite (rather than just a new constructor) fails here. */

let non_drv_sorts: list(Sort.t) = [
  Any,
  Pat,
  Typ,
  TPat,
  Rul,
  Exp,
  Mod,
  Sig,
  MPat,
];

let sort_strings = () =>
  List.iter(
    non_drv_sorts,
    ~f=s => {
      check(string, "to_string is show", Sort.show(s), Sort.to_string(s));
      check(string, "class_of is show", Sort.show(s), Sort.class_of(s));
    },
  );

let syntax_error_sorts = () => {
  let is = Mark.is_syntax_error;
  check(bool, "Exp BadToken", true, is(Exp, [BadToken("$")]));
  check(bool, "Pat IsMulti", true, is(Pat, [IsMulti]));
  check(bool, "Exp type error", false, is(Exp, [Free("x")]));
  check(bool, "Typ parse failure", true, is(Typ, [TypParseFailure]));
  check(bool, "Typ BadToken", true, is(Typ, [Free("x"), BadToken("$")]));
  /* The remaining sorts never count as syntax errors, whatever the marks. */
  List.iter([Sort.Any, TPat, Rul, Mod, Sig, MPat, Drv(Exp)], ~f=s =>
    check(
      bool,
      Sort.show(s) ++ " never",
      false,
      is(s, [BadToken("$"), IsMulti, TypParseFailure]),
    )
  );
};

let irrefutable = () => {
  open Coverage.Constraint;
  let yes = c => check(bool, show(c), true, is_irrefutable(c));
  let no = c => check(bool, show(c), false, is_irrefutable(c));
  yes(Truth);
  yes(Tuple([]));
  yes(Tuple([Truth, Tuple([Truth])]));
  no(Tuple([Truth, SInt(1)]));
  no(Hole(None));
  no(Hole(Some(Truth)));
  no(BigInt(Bigint.of_int(1)));
  no(SInt(1));
  no(Float(1.));
  no(String("a"));
  no(Ap("A", None));
  no(Ap("A", Some(Truth)));
};

let color_lightness = () => {
  module C = BuiltinsADT.Color;
  let l = c => BuiltinsColor.lightness(c);
  check(float(1e-9), "transparent", 0., l(C.Transparent));
  check(float(1e-9), "oklch", 42., l(C.Oklch(42., 0.1, 10.)));
  check(float(1e-9), "fade", 42., l(C.Fade(C.Oklch(42., 0.1, 10.), 50.)));
  check(
    float(1e-9),
    "faded transparent",
    0.,
    l(C.Fade(C.Transparent, 5.)),
  );
};

let bad_entry_ignored = () => {
  let arrow =
    Typ.temp(
      Arrow(Typ.temp(Atom(Int)), Typ.temp(Var(TyVar.of_written("a")))),
    );
  let ann = ConstructorMap.mk_variant_ann(~ids=[], ());
  let sum = (entries): Typ.t => Typ.temp(Sum(entries));
  check(
    bool,
    "BadEntry arrow has no fun",
    false,
    Typ.has_fun(sum([ConstructorMap.BadEntry(arrow)])),
  );
  check(
    bool,
    "nullary ctr has no fun",
    false,
    Typ.has_fun(sum([ConstructorMap.Variant("A", ann, None)])),
  );
  check(
    bool,
    "ctr with arrow has fun",
    true,
    Typ.has_fun(sum([ConstructorMap.Variant("A", ann, Some(arrow))])),
  );
  check(
    list(string),
    "free_variables skips BadEntry and nullary ctrs",
    ["x"],
    ConstructorMap.free_variables(
      _ => ["x"],
      [
        ConstructorMap.BadEntry(arrow),
        Variant("A", ann, None),
        Variant("B", ann, Some(arrow)),
      ],
    ),
  );
};

/* ConstructorMap's pairwise matches over two variants: an entry pair that
   venn_regions puts together (same constructor) can still differ in arity
   or be a good entry against a bad one. */
let constructor_map_pairs = () => {
  let ann = ConstructorMap.empty_variant_ann;
  let a = (v): ConstructorMap.variant(int) =>
    ConstructorMap.Variant("A", ann, v);
  let b = (v): ConstructorMap.variant(int) =>
    ConstructorMap.Variant("B", ann, v);
  let bad = (x): ConstructorMap.variant(int) => ConstructorMap.BadEntry(x);
  let show = m => ConstructorMap.show(Format.pp_print_int, m);
  let map =
    testable(Fmt.of_to_string(show), (x, y) =>
      String.equal(show(x), show(y))
    );
  let eq = ConstructorMap.equal(Int.equal);
  check(
    bool,
    "equal: same payload",
    true,
    eq([a(Some(1))], [a(Some(1))]),
  );
  check(
    bool,
    "equal: other payload",
    false,
    eq([a(Some(1))], [a(Some(2))]),
  );
  check(bool, "equal: nullary", true, eq([a(None)], [a(None)]));
  check(
    bool,
    "equal: Some vs None",
    false,
    eq([a(Some(1))], [a(None)]),
  );
  check(
    bool,
    "equal: None vs Some",
    false,
    eq([a(None)], [a(Some(1))]),
  );
  check(bool, "equal: bad entries", true, eq([bad(1)], [bad(1)]));
  check(bool, "equal: other bad", false, eq([bad(1)], [bad(2)]));
  check(bool, "equal: other ctr", false, eq([a(None)], [b(None)]));
  let meet =
    ConstructorMap.meet(Int.equal, (x, y) => x == y ? Some(x) : None);
  check(
    option(map),
    "meet: same payload",
    Some([a(Some(1))]),
    meet([a(Some(1))], [a(Some(1))]),
  );
  check(
    option(map),
    "meet: payload clash",
    None,
    meet([a(Some(1))], [a(Some(2))]),
  );
  check(
    option(map),
    "meet: nullary",
    Some([a(None)]),
    meet([a(None)], [a(None)]),
  );
  check(
    option(map),
    "meet: Some vs None",
    None,
    meet([a(Some(1))], [a(None)]),
  );
  check(
    option(map),
    "meet: None vs Some",
    None,
    meet([a(None)], [a(Some(1))]),
  );
  check(
    option(map),
    "meet: bad entries",
    Some([bad(1)]),
    meet([bad(1)], [bad(1)]),
  );
  let synswitch = ConstructorMap.match_synswitch((+), Int.equal);
  check(
    map,
    "synswitch: both payloads",
    [a(Some(3))],
    synswitch([a(Some(1))], [a(Some(2))]),
  );
  check(
    map,
    "synswitch: Some vs None keeps left",
    [a(Some(1))],
    synswitch([a(Some(1))], [a(None)]),
  );
  check(
    map,
    "synswitch: None vs Some keeps left",
    [a(None)],
    synswitch([a(None)], [a(Some(2))]),
  );
  check(
    map,
    "synswitch: nullary",
    [a(None)],
    synswitch([a(None)], [a(None)]),
  );
  check(
    map,
    "synswitch: bad entries keep left",
    [bad(1)],
    synswitch([bad(1)], [bad(1)]),
  );
};

/* Info.class_of and Info.is_error on every kind of info statics reaches
   from an expression (Exp, Pat, Typ, TPat), plus a Secondary info, which
   statics never puts in the map. Non-derivation infos are classed by their
   sort and are errors exactly when they carry marks. */
let info_classes = () => {
  let term =
    switch (
      Haz3lcore.Parser.to_term(
        "type T = Int in let f : T -> T = fun x -> y in f",
        ~root=Exp,
      )
    ) {
    | Some(e) => e
    | None => fail("parse")
    };
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let secondary: Info.t =
    Secondary({
      id: Id.mk(),
      cls: Secondary(Comment),
      sort: Exp,
      ctx: Ctx.empty,
    });
  let infos = [secondary, ...Id.Map.data(info_map)];
  List.iter(
    infos,
    ~f=i => {
      check(
        string,
        "class_of is the sort",
        Sort.show(Info.sort_of(i)),
        Info.class_of(i),
      );
      check(
        bool,
        "is_error iff marked",
        !List.is_empty(Info.marks_of(i)),
        Info.is_error(i),
      );
    },
  );
  let kinds =
    List.map(
      infos,
      ~f=
        fun
        | Info.InfoExp(_) => "exp"
        | InfoPat(_) => "pat"
        | InfoTyp(_) => "typ"
        | InfoTPat(_) => "tpat"
        | InfoMod(_) => "mod"
        | InfoSig(_) => "sig"
        | InfoMPat(_) => "mpat"
        | Secondary(_) => "secondary"
        | InfoDrv(_) => "drv",
    )
    |> List.dedup_and_sort(~compare=String.compare);
  check(
    list(string),
    "kinds covered",
    ["exp", "pat", "secondary", "tpat", "typ"],
    kinds,
  );
  check(
    bool,
    "free y is an error",
    true,
    List.exists(infos, ~f=Info.is_error),
  );
  check(
    bool,
    "most infos are fine",
    true,
    List.exists(infos, ~f=i => !Info.is_error(i)),
  );
};

/* has_fun_up_to_aliases looks through an alias into a sum, where only a
   constructor carrying a function counts. */
let sum_up_to_aliases = () => {
  module F = IdTagged.FreshGrammar;
  let arrow = F.Typ.arrow(F.Typ.int(), F.Typ.int());
  let ann = ConstructorMap.mk_variant_ann(~ids=[], ());
  let sum = (entries): Typ.t => Typ.temp(Sum(entries));
  let ctx =
    Ctx.extend_alias(Ctx.empty, TyVar.of_written("F"), Id.mk(), arrow);
  let has = Typ.has_fun_up_to_aliases(ctx);
  check(
    bool,
    "BadEntry arrow",
    false,
    has(sum([ConstructorMap.BadEntry(arrow)])),
  );
  check(
    bool,
    "nullary ctr",
    false,
    has(sum([ConstructorMap.Variant("A", ann, None)])),
  );
  check(
    bool,
    "ctr carrying an alias of a function",
    true,
    has(
      sum([
        ConstructorMap.BadEntry(F.Typ.int()),
        Variant("A", ann, None),
        Variant("B", ann, Some(F.Typ.var("F"))),
      ]),
    ),
  );
  check(
    bool,
    "ctr carrying Int",
    false,
    has(sum([ConstructorMap.Variant("A", ann, Some(F.Typ.int()))])),
  );
};

/* ReusePass.update_reuse_map_after_effects: only a pattern match binds;
   every other effect leaves the reuse map as it was. */
let reuse_effects = () => {
  module F = IdTagged.FreshGrammar;
  let rhs = F.Exp.int(1);
  let x = F.Pat.var("x");
  let seeded =
    IncrEval.update_maps_after_binding(
      ~rhs_reused=true,
      ~source_id=Id.mk(),
      F.Pat.var("z"),
      ~reuse_map=IncrEval.empty_reuse_map,
    );
  let fold = (~rhs_reused=_ => true, effects) =>
    ReusePass.update_reuse_map_after_effects(
      ~rhs_reused,
      ~reuse_map=seeded,
      effects,
    );
  let same = (name, effects) =>
    check(
      bool,
      name,
      true,
      IncrEval.equal_reuse_map(seeded, fold(effects)),
    );
  same("no effects", []);
  same(
    "test",
    [
      RecordTest({
        exp: rhs,
        status: TestStatus.Pass,
        hint: "",
      }),
    ],
  );
  same("stack frame", [RecordStackFrame(Some("f"), Some(rhs), None)]);
  same("theorem", [RecordTheorem(Id.mk(), "t", Environment.empty, rhs)]);
  same("print", [RecordPrint(rhs)]);
  let bind = rhs_reused =>
    IncrEval.update_maps_after_binding(
      ~rhs_reused,
      ~source_id=DHExp.rep_id(rhs),
      x,
      ~reuse_map=seeded,
    );
  let pat_match =
    EvaluatorState.RecordPatMatch({
      pat: x,
      rhs,
      samples: [],
    });
  check(
    bool,
    "pattern match binds x",
    false,
    IncrEval.equal_reuse_map(seeded, fold([pat_match])),
  );
  List.iter([true, false], ~f=reused =>
    check(
      bool,
      "pattern match binds as update_maps_after_binding",
      true,
      IncrEval.equal_reuse_map(
        bind(reused),
        fold(
          ~rhs_reused=id => Id.equal(id, DHExp.rep_id(rhs)) && reused,
          [
            RecordPrint(rhs),
            pat_match,
            RecordTest({
              exp: rhs,
              status: Fail,
              hint: "",
            }),
          ],
        ),
      ),
    )
  );
};

let tests = (
  "ExhaustiveLanguage",
  [
    test_case("Sort.to_string/class_of", `Quick, sort_strings),
    test_case("Mark.is_syntax_error by sort", `Quick, syntax_error_sorts),
    test_case("Constraint.is_irrefutable", `Quick, irrefutable),
    test_case("BuiltinsColor.lightness", `Quick, color_lightness),
    test_case("Sum BadEntry ignored", `Quick, bad_entry_ignored),
    test_case(
      "ConstructorMap pairwise matches",
      `Quick,
      constructor_map_pairs,
    ),
    test_case("Info.class_of/is_error", `Quick, info_classes),
    test_case("Typ.has_fun_up_to_aliases sums", `Quick, sum_up_to_aliases),
    test_case("ReusePass effect fold", `Quick, reuse_effects),
  ],
);
