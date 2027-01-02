open Alcotest;
open Language;

let parse = Test_Statics_Prelude.parse_typ;

/* One that nobody has closed is a mistake of Hazel, and is not taken for one
   whose members are not known, which any other agrees with. */
let raises = () =>
  check_raises("read", Sig.OpenSignature, () =>
    ignore(Part.of_typ(parse("{ type T; let x : T }")): Part.t)
  );

/* A type function, an entry of it, and what it needs of each parameter. */
let uses =
  Definition.[
    ("abs (a, b) -> (a, [b] -> a)", [], [Compatible, Compatible]),
    ("rec L -> abs (a, b) -> (a, L(a, b))", [], [Compatible, Idle]),
    /* They change places in the call. */
    (
      "rec L -> abs (a, b, c) -> + E + C(a, L(b, a, c))",
      [],
      [Compatible, Compatible, Idle],
    ),
    ("rec T -> abs a -> + E + C(T([a]))", [], [Idle]),
    /* The entries of one definition. */
    ("rec T -> abs a -> (x = [T([a])..x], y = a)", ["x"], [Idle]),
    ("rec T -> abs a -> (x = [T([a])..x], y = a)", ["y"], [Compatible]),
    /* The extension hides the first `x`. */
    ("abs (a, b) -> (x = a, y = Int) ... (x = b)", [], [Idle, Compatible]),
    ("abs (a, b) -> (abs c -> [b])(a)", [], [Idle, Compatible]),
    ("abs a -> rec R -> (a, abs b -> R)", [], [Compatible]),
    /* What is bound inside does not count. */
    ("abs a -> poly a -> a", [], [Idle]),
    /* After the head there is another parameter. */
    ("abs a -> abs b -> [b]", [], [Idle, Compatible]),
  ];

let use =
  testable(
    Fmt.of_to_string(
      fun
      | Definition.Idle => "idle"
      | Compatible => "needed"
      | Exact => "needed in a path",
    ),
    Poly.(==),
  );

let needed = () =>
  List.iter(
    uses,
    ~f=((ty, entry, expected)) => {
      let params = List.is_empty(entry) ? 0 : List.length(expected);
      let s = Definition.scope(Ctx.empty);
      check(
        list(use),
        ty,
        expected,
        Definition.uses_of_parameters(
          s,
          ~params,
          ~entry,
          Definition.of_typ(s, parse(ty)),
        ),
      );
    },
  );

let contractive = () =>
  List.iter(
    [
      ("rec a -> a", false),
      ("rec a -> [a]", true),
      ("rec a -> (a)", false),
      ("rec F -> abs a -> F([a])", false),
      ("rec F -> (abs a -> a)(F)", false),
      ("rec F -> abs a -> (abs (b, c) -> b)(a, F(a))", true),
      ("rec F -> abs a -> F", false),
      ("rec a -> rec b -> a", false),
      /* The inner one is not, and is an error of its own. */
      ("rec a -> rec b -> b", true),
      ("rec a -> rec ? -> a", false),
      ("rec F -> (l = F, m = Int)..l", false),
      ("rec F -> (l = F, m = Int)..m", true),
      /* Here it is the entry that is wrong. */
      ("rec a -> a..x", true),
    ],
    ~f=((ty, expected)) =>
    check(
      bool,
      ty,
      expected,
      Definition.is_contractive(Ctx.empty, parse(ty)),
    )
  );

let tests = (
  "Types that have been read",
  [
    test_case("a signature that is not closed", `Quick, raises),
    test_case("what a definition needs", `Quick, needed),
    test_case("contractive", `Quick, contractive),
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="one object in many places is read once",
        ~count=30,
        QCheck_Util.arb_shared_typ(~steps=40),
        steps => {
          ignore(Part.of_typ(QCheck_Util.shared_typ(steps)): Part.t);
          true;
        },
      ),
    ),
  ],
);
