/* EvalCtx.compose plugs an expression into the hole (Mark) of an
   evaluation context, rebuilding each frame around it. These tests pin
   down, frame by frame, where the plugged expression ends up, that each
   rebuilt node carries its frame's ids, and that the zipper-style frames
   (Tuple, ListLit, DeferredAp2, MultiHole, MatchRule) store the elements
   left of the hole in reverse order. */
open Alcotest;
open Language;
open IdTagged.FreshGrammar;

let exp =
  testable(Fmt.using(DHExp.show, Fmt.string), Equality.syntactic.exp);

let frame = (~ids=[Id.mk()], term): EvalCtx.t =>
  Term({
    term,
    ids,
  });

/* Distinct leaves so a misplaced plug shows up as a mismatch. */
let hole_fill = () => Exp.string("plugged");
let a = () => Exp.int(1);
let b = () => Exp.int(2);
let c = () => Exp.int(3);
let x = () => Pat.var("x");

let plus: Operators.op_bin = Int(Plus);

/* Also pins id preservation: a Term frame's ids must survive on the
   rebuilt node, and Mark must leave the plugged expression's ids alone. */
let check_compose = (msg, ctx: EvalCtx.t, expected) => {
  let d = hole_fill();
  let composed = EvalCtx.compose(ctx, d);
  check(exp, msg, expected, composed);
  let expected_ids =
    switch (ctx) {
    | Term({ ids, _ }) => ids
    | Mark => IdTagged.ids(d)
    };
  check(
    list(string),
    msg ++ ": ids",
    List.map(~f=Id.to_string, expected_ids),
    List.map(~f=Id.to_string, IdTagged.ids(composed)),
  );
};

let in_frame = term => frame(term(EvalCtx.Mark));

let mark_tests = [
  test_case("Mark is the identity", `Quick, () =>
    check_compose("Mark", Mark, hole_fill())
  ),
];

let binary_frame_tests = [
  test_case(
    "Left and right frames plug the matching side",
    `Quick,
    () => {
      check_compose(
        "Seq1",
        in_frame(m => Seq1(m, a())),
        Exp.seq(hole_fill(), a()),
      );
      check_compose(
        "Seq2",
        in_frame(m => Seq2(a(), m)),
        Exp.seq(a(), hole_fill()),
      );
      check_compose(
        "Ap1",
        in_frame(m => Ap1(Forward, m, a())),
        Exp.ap(Forward, hole_fill(), a()),
      );
      check_compose(
        "Ap2",
        in_frame(m => Ap2(Reverse, a(), m)),
        Exp.ap(Reverse, a(), hole_fill()),
      );
      check_compose(
        "BinOp1",
        in_frame(m => BinOp1(plus, m, a())),
        Exp.bin_op(plus, hole_fill(), a()),
      );
      check_compose(
        "BinOp2",
        in_frame(m => BinOp2(plus, a(), m)),
        Exp.bin_op(plus, a(), hole_fill()),
      );
      check_compose(
        "Cons1",
        in_frame(m => Cons1(m, a(), Typ.unknown(Internal))),
        Exp.cons(~ty=Typ.unknown(Internal), hole_fill(), a()),
      );
      check_compose(
        "Cons2",
        in_frame(m => Cons2(a(), m, Typ.unknown(Internal))),
        Exp.cons(~ty=Typ.unknown(Internal), a(), hole_fill()),
      );
      check_compose(
        "ListConcat1",
        in_frame(m => ListConcat1(m, a(), Typ.unknown(Internal))),
        Exp.list_concat(~ty=Typ.unknown(Internal), hole_fill(), a()),
      );
      check_compose(
        "ListConcat2",
        in_frame(m => ListConcat2(a(), m, Typ.unknown(Internal))),
        Exp.list_concat(~ty=Typ.unknown(Internal), a(), hole_fill()),
      );
      check_compose(
        "TupleExtension1",
        in_frame(m => TupleExtension1(m, a())),
        Exp.tuple_extension(hole_fill(), a()),
      );
      check_compose(
        "TupleExtension2",
        in_frame(m => TupleExtension2(a(), m)),
        Exp.tuple_extension(a(), hole_fill()),
      );
      check_compose(
        "Dot",
        in_frame(m => Dot(m, Label.label("a"))),
        Exp.dot(hole_fill(), Label.label("a")),
      );
    },
  ),
  test_case(
    "If frames plug the condition or the chosen branch",
    `Quick,
    () => {
      check_compose(
        "If1",
        in_frame(m => If1(m, a(), b())),
        Exp.if_(hole_fill(), a(), b()),
      );
      check_compose(
        "If2",
        in_frame(m => If2(a(), m, b())),
        Exp.if_(a(), hole_fill(), b()),
      );
      check_compose(
        "If3",
        in_frame(m => If3(a(), b(), m)),
        Exp.if_(a(), b(), hole_fill()),
      );
    },
  ),
];

let unary_frame_tests = [
  test_case(
    "Single-child frames wrap the plugged expression",
    `Quick,
    () => {
      check_compose("Test", in_frame(m => Test(m)), Exp.test(hole_fill()));
      check_compose(
        "HintedTest",
        in_frame(m => HintedTest(m, a())),
        Exp.hinted_test(hole_fill(), a()),
      );
      check_compose(
        "Parens",
        in_frame(m => Parens(m)),
        Exp.parens(hole_fill()),
      );
      check_compose(
        "UnOp",
        in_frame(m => UnOp(Bool(Not), m)),
        Exp.un_op(Bool(Not): Operators.op_un, hole_fill()),
      );
      check_compose(
        "Tuple, labeled entry",
        in_frame(m =>
          Tuple(
            Labeled(IdTagged.IdTag.fresh(), Label.label("l"), m),
            ([], []),
          )
        ),
        Exp.tuple_entries([Exp.labeled("l", hole_fill())]),
      );
      check_compose(
        "Asc",
        in_frame(m => Asc(m, Typ.int())),
        Exp.asc(hole_fill(), Typ.int()),
      );
      check_compose(
        "TypAp",
        in_frame(m => TypAp(m, Typ.int())),
        Exp.typ_ap(hole_fill(), Typ.int()),
      );
      check_compose(
        "DeferredAp1",
        in_frame(m => DeferredAp1(m, [Unlabeled(a()), Unlabeled(b())])),
        Exp.deferred_ap(hole_fill(), [a(), b()]),
      );
    },
  ),
  test_case(
    "Binding frames plug the definition or the body",
    `Quick,
    () => {
      check_compose(
        "Let1",
        in_frame(m => Let1(x(), m, a())),
        Exp.let_(x(), hole_fill(), a()),
      );
      check_compose(
        "Let2",
        in_frame(m => Let2(x(), a(), m)),
        Exp.let_(x(), a(), hole_fill()),
      );
      check_compose(
        "Theorem",
        in_frame(m => Theorem(Hyp.var("x"), a(), m)),
        Exp.theorem(Hyp.var("x"), a(), hole_fill()),
      );
      check_compose(
        "Fun",
        in_frame(m => Fun(x(), m, None, Some("f"))),
        Exp.fn(x(), hole_fill(), None, Some("f")),
      );
      check_compose(
        "FixF",
        in_frame(m => FixF(x(), m, None)),
        Exp.fix_f(x(), hole_fill(), None),
      );
      check_compose(
        "MatchScrut",
        in_frame(m => MatchScrut(m, [(Pat.wild(), a())])),
        Exp.match(hole_fill(), [(Pat.wild(), a())]),
      );
    },
  ),
  test_case(
    "Closure and Filter keep their environment and filter",
    `Quick,
    () => {
      let env = Environment.extend(Environment.Empty, ("y", a()));
      check_compose(
        "Closure",
        in_frame(m => Closure(env, m)),
        Exp.closure(env, hole_fill()),
      );
      let flt: TermBase.StepperFilterKind.t = Residue(Step, 0);
      check_compose(
        "Filter",
        in_frame(m => Filter(flt, m)),
        Language.Exp.fresh(Filter(flt, hole_fill())),
      );
    },
  ),
];

/* Zipper frames hold (left, right) with left stored innermost-first,
   i.e. reversed relative to source order. */
let zipper_frame_tests = [
  test_case("Tuple: left siblings are stored reversed", `Quick, () =>
    check_compose(
      "Tuple",
      in_frame(m =>
        Tuple(
          Unlabeled(m),
          ([Unlabeled(b()), Unlabeled(a())], [Unlabeled(c())]),
        )
      ),
      Exp.tuple([a(), b(), hole_fill(), c()]),
    )
  ),
  test_case("ListLit: left siblings are stored reversed", `Quick, () =>
    check_compose(
      "ListLit",
      in_frame(m =>
        ListLit(m, ([b(), a()], [c()]), Typ.unknown(Internal))
      ),
      Exp.list_lit(~ty=Typ.unknown(Internal), [a(), b(), hole_fill(), c()]),
    )
  ),
  test_case(
    "ListLit: hole at either end",
    `Quick,
    () => {
      check_compose(
        "first",
        in_frame(m => ListLit(m, ([], [a(), b()]), Typ.unknown(Internal))),
        Exp.list_lit(~ty=Typ.unknown(Internal), [hole_fill(), a(), b()]),
      );
      check_compose(
        "last",
        in_frame(m => ListLit(m, ([b(), a()], []), Typ.unknown(Internal))),
        Exp.list_lit(~ty=Typ.unknown(Internal), [a(), b(), hole_fill()]),
      );
    },
  ),
  test_case("DeferredAp2: left args are stored reversed", `Quick, () =>
    check_compose(
      "DeferredAp2",
      in_frame(m =>
        DeferredAp2(
          Exp.var("f"),
          Unlabeled(m),
          ([Unlabeled(b()), Unlabeled(a())], [Unlabeled(c())]),
        )
      ),
      Exp.deferred_ap(Exp.var("f"), [a(), b(), hole_fill(), c()]),
    )
  ),
  test_case("MultiHole: plugged expression becomes an Exp child", `Quick, () =>
    check_compose(
      "MultiHole",
      in_frame(m => MultiHole(m, ([Exp(b()), Exp(a())], [Exp(c())]))),
      Exp.multi_hole([Exp(a()), Exp(b()), Exp(hole_fill()), Exp(c())]),
    )
  ),
  test_case(
    "MatchRule: plugs the body of the focused rule",
    `Quick,
    () => {
      let r = (n, e) => (Pat.int(n), e);
      check_compose(
        "MatchRule",
        in_frame(m =>
          MatchRule(
            Exp.var("s"),
            Pat.int(2),
            m,
            ([r(1, a()), r(0, b())], [r(3, c())]),
          )
        ),
        Exp.match(
          Exp.var("s"),
          [r(0, b()), r(1, a()), r(2, hole_fill()), r(3, c())],
        ),
      );
    },
  ),
];

let structure_tests = [
  test_case(
    "Nested frames compose outermost-first",
    `Quick,
    () => {
      /* (1 + [.]) :: 2  with the hole filled */
      let ctx =
        in_frame(m =>
          Cons1(frame(BinOp2(plus, a(), m)), b(), Typ.unknown(Internal))
        );
      check_compose(
        "Cons1(BinOp2)",
        ctx,
        Exp.cons(
          ~ty=Typ.unknown(Internal),
          Exp.bin_op(plus, a(), hole_fill()),
          b(),
        ),
      );
    },
  ),
  test_case(
    "Each rebuilt node carries its frame's ids",
    `Quick,
    () => {
      let outer_ids = [Id.mk(), Id.mk()];
      let inner_ids = [Id.mk()];
      let ctx =
        frame(
          ~ids=outer_ids,
          Seq1(frame(~ids=inner_ids, Parens(Mark)), a()),
        );
      let composed = EvalCtx.compose(ctx, hole_fill());
      check(
        list(string),
        "outer ids",
        List.map(~f=Id.to_string, outer_ids),
        List.map(~f=Id.to_string, IdTagged.ids(composed)),
      );
      switch (DHExp.term_of(composed)) {
      | Seq(inner, _) =>
        check(
          list(string),
          "inner ids",
          List.map(~f=Id.to_string, inner_ids),
          List.map(~f=Id.to_string, IdTagged.ids(inner)),
        )
      /* Intentional wildcard: any other expression shape fails the test. */
      | _ => fail("expected a Seq")
      };
    },
  ),
  test_case(
    "The plugged expression is inserted as-is",
    `Quick,
    () => {
      let d = hole_fill();
      let composed = EvalCtx.compose(in_frame(m => Test(m)), d);
      switch (DHExp.term_of(composed)) {
      | Test(d') => check(bool, "physically equal", true, phys_equal(d, d'))
      /* Intentional wildcard: any other expression shape fails the test. */
      | _ => fail("expected a Test")
      };
    },
  ),
];

let tests = (
  "EvalCtx.compose",
  mark_tests
  @ binary_frame_tests
  @ unary_frame_tests
  @ zipper_frame_tests
  @ structure_tests,
);
