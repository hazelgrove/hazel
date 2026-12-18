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

let tests = (
  "ExhaustiveLanguage",
  [
    test_case("Sort.to_string/class_of", `Quick, sort_strings),
    test_case("Mark.is_syntax_error by sort", `Quick, syntax_error_sorts),
    test_case("Constraint.is_irrefutable", `Quick, irrefutable),
    test_case("BuiltinsColor.lightness", `Quick, color_lightness),
    test_case("Sum BadEntry ignored", `Quick, bad_entry_ignored),
  ],
);
