open Alcotest;
open Haz3lcore;
open Language;
open Base;
open EditingPrelude;
open ReadBack;

let equivalent_to_make_term = (serialized: string) => {
  switch (
    Parser.to_term(serialized, ~root=Exp),
    Parser.to_segment(serialized, ~root=Exp),
  ) {
  | (Some(exp), Some(seg)) =>
    check(
      string,
      "Make term text equivalent: " ++ serialized,
      serialized,
      print_seg(seg),
    );
    print_seg(exp_to_segment(exp)) |> print_endline;
    check(
      segment,
      "Make term segments equivalent: " ++ serialized,
      seg,
      exp_to_segment(exp),
    );
  | _ => Alcotest.fail("Failed to parse term")
  };
};

let type_equivalent_to_make_term = (type_serialized: string) => {
  let expr_serialized = "1:" ++ type_serialized;
  equivalent_to_make_term(expr_serialized);
};

module TempGrammar =
  Grammar.Factory({
    type t = IdTagged.IdTag.t;
    let default_value: unit => IdTagged.IdTag.t = () => IdTagged.IdTag.temp();
  });
/* What the result of [program] prints as. */
let shown_result = (program: string): string =>
  print_seg(
    exp_to_segment(
      Test_Evaluator_Prelude.(evaluate(elaborate(parse_exp(program)))),
    ),
  );

/* A piece that is all a hole holds is printed with the sorts that typing the
   print gives it, not those of its own sort. */
let sole_piece_sorts = (seg: Segment.t): list((string, Sort.t)) =>
  List.filter_map(
    seg,
    ~f=
      fun
      | Piece.Tile(t) =>
        Some((Tile.token(t, List.hd_exn(t.shards)), Tile.mold(t).Mold.out))
      | _ => None,
  );

let a_sole_piece_in_a_hole =
  test_case("A piece alone in a hole is molded as typed", `Quick, () =>
    List.iter(
      IdTagged.FreshGrammar.[
        Grammar.Pat(Pat.wild()),
        Grammar.Pat(Pat.var("a")),
        Grammar.TPat(TPat.var("a")),
        Grammar.Typ(Typ.var("T")),
      ],
      ~f=piece => {
        let printed =
          ExpToSegment.any_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            Grammar.Exp(Language.Exp.fresh(MultiHole([piece]))),
          );
        let text = print_seg(printed);
        let typed = Option.value_exn(Parser.to_segment(~root=Exp, text));
        check(
          list(pair(string, testable(Sort.pp, Sort.equal))),
          text,
          sole_piece_sorts(typed),
          sole_piece_sorts(printed),
        );
      },
    )
  );

let tests = (
  "ExpToSegment",
  [
    test_case("A test hint prints through a dynamic error", `Quick, () =>
      TempGrammar.Exp.(
        {
          let show_hint = h =>
            print_seg(exp_to_segment(hinted_test(bool(true), h)));
          check(
            Alcotest.string,
            "hint",
            show_hint(int(1)),
            show_hint(dynamic_error_hole(int(1), DivideByZero)),
          );
        }
      )
    ),
    test_case(
      "A zero spelled with a minus groups as what is printed of it",
      `Quick,
      () => {
        let program = Test_Menhir.make_term_parse("fun (-0)(x) -> 1");
        let shows = (spelling, ~use_literal_lexemes) =>
          check(
            string,
            "callee",
            spelling,
            print_seg(
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings={
                  ...ExpToSegment.Settings.editable(~inline=true),
                  use_literal_lexemes,
                },
                program,
              ),
            ),
          );
        shows("fun (-0)(x) -> 1", ~use_literal_lexemes=true);
        shows("fun 0(x) -> 1", ~use_literal_lexemes=false);
      },
    ),
    test_case(
      "A callee printed by its value needs no parentheses for its spelling",
      `Quick,
      () => {
        let zero = {
          ...IdTagged.IdTag.fresh(),
          lexeme: Some("-0"),
        };
        let call =
          IdTagged.FreshGrammar.Exp.(
            ap(Forward, int(~ann=zero, 0), int(1))
          );
        let shows = (expected, ~inline, ~use_literal_lexemes) =>
          check(
            string,
            "call",
            expected,
            print_seg(
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings={
                  ...ExpToSegment.Settings.editable(~inline),
                  use_literal_lexemes,
                },
                call,
              ),
            ),
          );
        List.iter(
          [true, false],
          ~f=inline => {
            shows("(-0)(1)", ~inline, ~use_literal_lexemes=true);
            shows("0(1)", ~inline, ~use_literal_lexemes=false);
          },
        );
      },
    ),
    a_sole_piece_in_a_hole,
    test_case(
      "A negative zero pattern stays grouped before application",
      `Quick,
      () => {
        let src = "fun (-0)(x) -> 1";
        let e = Test_Menhir.make_term_parse(src);
        let printed = print_seg(exp_to_segment(e));
        check(string, "negative zero callee", src, printed);
        Test_Menhir.alco_check(
          "pattern application",
          e,
          Test_Menhir.make_term_parse(printed),
        );
      },
    ),
    test_case(
      "A malformed type binder keeps all its commas",
      `Quick,
      () => {
        let src = "type a, b, c = Int in 1";
        let e = Option.value_exn(Parser.to_term(src, ~root=Exp));
        let printed = print_seg(exp_to_segment(e));
        check(string, "the two commas", src, printed);
        Test_Menhir.alco_check(
          "type binder",
          e,
          Option.value_exn(Parser.to_term(printed, ~root=Exp)),
        );
      },
    ),
    test_case(
      "Copying a postfix in a hole preserves its grouping",
      `Quick,
      () => {
        let e = Option.value_exn(Parser.to_term("x:a b(c) + 1", ~root=Exp));
        let print = e => print_seg(exp_to_segment(e));
        let copied = (continue, t) =>
          continue(IdTagged.fast_copy(Id.mk(), t));
        let fast =
          Exp.map_term(
            ~f_exp=copied,
            ~f_typ=Language.Grammar.map_written(copied),
            e,
          );
        List.iter(
          [Exp.replace_all_ids(e), fast],
          ~f=copy => {
            check(bool, print(copy), true, Printed.equal.exp(e, copy));
            check(string, "postfix", print(e), print(copy));
          },
        );
      },
    ),
    test_case(
      "TypToSegment highlights the changed temporary label",
      `Quick,
      () => {
        let mk = names => {
          let fields =
            List.map(names, ~f=name =>
              Typ.labeled_entry(name, Typ.temp(Atom(Int)))
            );
          Typ.temp(Prod(fields));
        };
        let (seg, changed) =
          Test_TypToSegment.shown_diff(
            ~settings=exp_to_segment_settings,
            ~against=mk(["a", "b"]),
            mk(["a", "c"]),
          );
        let rec marked = seg =>
          List.concat_map(
            seg,
            ~f=
              fun
              | Piece.Tile(t) =>
                (Id.Set.mem(changed, t.id) ? Tile.label(t) : [])
                @ List.concat_map(t.children, ~f=marked)
              | Piece.Secondary(_)
              | Piece.Grout(_)
              | Piece.Projector(_) => [],
          );
        check(list(string), "only c is highlighted", ["c"], marked(seg));
      },
    ),
    test_case(
      "Labeled tuple serialization adds exactly one pair of parens", `Quick, () => {
      TempGrammar.Exp.(
        List.iter(
          [
            (tuple_entries([labeled("a", int(1))]), "(a=1)"),
            (
              tuple_entries([labeled("a", int(1)), Unlabeled(int(2))]),
              "(a=1, 2)",
            ),
          ],
          ~f=((tuple, expected)) => {
          List.iter([tuple, parens(tuple)], ~f=exp =>
            check(
              option(segment),
              "labeled tuple parentheses",
              Parser.to_segment(expected, ~root=Exp),
              Some(exp_to_segment(exp)),
            )
          )
        })
      )
    }),
    test_case(
      "A constructor pattern's tuple argument is in its parentheses",
      `Quick,
      () =>
      switch (Parser.to_term("fun R(w, h) -> w", ~root=Exp)) {
      | Some(e) =>
        check(
          string,
          "pattern",
          "fun R(w, h) -> w",
          print_seg(exp_to_segment(e)),
        )
      | None => Alcotest.fail("Failed to parse")
      }
    ),
    test_case(
      "A variant's tuple payload is in its application's parentheses",
      `Quick,
      () =>
      switch (Parser.to_term("1 : (+ R(Float, Float))", ~root=Exp)) {
      | Some({ term: Asc(_, ty), _ }) =>
        let t =
          switch (Language.Typ.written_term(ty)) {
          | Parens(t) => t
          | _ => Alcotest.fail("missing parentheses")
          };
        check(
          string,
          "type",
          "+ R(Float, Float)",
          print_seg(
            TypToSegment.typ_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=exp_to_segment_settings,
              t,
            ),
          ),
        );
      | _ => Alcotest.fail("Failed to parse the ascription")
      }
    ),
    test_case("A module is not wrapped in parentheses", `Quick, () =>
      switch (Parser.to_term("let m = {let x = 1} in m", ~root=Exp)) {
      | Some(e) =>
        check(
          string,
          "module",
          "let m = { let x = 1 } in m",
          print_seg(exp_to_segment(e)),
        )
      | None => Alcotest.fail("Failed to parse")
      }
    ),
    /* A later member's BuiltinFun prints as its bare name, so save it
       before a ModVal of the same name can capture it. */
    test_case(
      "Save a shadowed builtin before the evaluated module",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let m =
          Exp.module_([
            Language.Mod.fresh(ModVal("string_length", Exp.int(1))),
            Language.Mod.fresh(
              ModVal(
                "y",
                Exp.fn(
                  Pat.var("s"),
                  Exp.ap(
                    Forward,
                    Exp.builtin_fun("string_length"),
                    Exp.var("s"),
                  ),
                  None,
                  None,
                ),
              ),
            ),
          ]);
        check(
          string,
          "printed without capture",
          "let string_length' = string_length in { let string_length = 1; let y = fun s -> string_length'(s) }",
          print_seg(exp_to_segment(m)),
        );
        /* In its own function it would be the function. */
        let own =
          Exp.module_([
            Language.Mod.fresh(
              ModVal(
                "string_length",
                Exp.fn(
                  Pat.var("s"),
                  Exp.ap(
                    Forward,
                    Exp.builtin_fun("string_length"),
                    Exp.var("s"),
                  ),
                  None,
                  None,
                ),
              ),
            ),
          ]);
        check(
          string,
          "printed without calling itself",
          "let string_length' = string_length in { let string_length = fun s -> string_length'(s) }",
          print_seg(exp_to_segment(own)),
        );
      },
    ),
    /* An item needs parens only where it would read as another item, or take
       in the next one. */
    test_case("Parentheses around a module's expression items", `Quick, () =>
      List.iter(
        ~f=
          text =>
            switch (Parser.to_term(text, ~root=Exp)) {
            | Some(e) =>
              check(string, text, text, print_seg(exp_to_segment(e)))
            | None => Alcotest.fail("Failed to parse " ++ text)
            },
        [
          "{ fun (x, y) -> x; 3 }",
          "{ typfun A -> 1; 2 }",
          "{ (1; 2); 3 }",
          "{ (fun x -> 1; 2); 3 }",
          "{ (let x = 1 in x); 3 }",
        ],
      )
    ),
    /* Text → term → text (parenthesized as for display) → the same term. */
    test_case("A type in a hole follows the type before it", `Quick, () =>
      List.iter(
        ~f=
          text => {
            let parse = (s): Language.Exp.t =>
              Option.value_exn(Parser.to_term(s, ~root=Exp));
            let printed = print_seg(exp_to_segment(parse(text)));
            let same =
              Language.Equality.(
                equality({
                  ...syntactic_settings,
                  ignore_parens: true,
                }).
                  exp
              );
            check(
              bool,
              text ++ " as " ++ printed,
              true,
              same(parse(text), parse(printed)),
            );
          },
        [
          "fun x : Int  y -> 1",
          "x:[Bool]  [1, 2]",
          "x:a() + 1",
          "x:a() :: 1",
          "x:a b() + 1",
          "x:a b(c) + 1",
          "x:a [b] + 1",
          "x:a b.c + 1",
          "x:a b(c).d",
        ],
      )
    ),
    /* A prefix form is an operand as it stands. In parens it would be the
       argument of the piece before it. */
    test_case(
      "Pieces of a hole take the parentheses they need only", `Quick, () =>
      List.iter(
        ~f=
          ((text, expected)) => {
            let parse = (s): Language.Exp.t =>
              Option.value_exn(Parser.to_term(s, ~root=Exp));
            let printed = print_seg(exp_to_segment(parse(text)));
            check(string, text, expected, printed);
            check(
              bool,
              "reads back: " ++ printed,
              true,
              Language.Equality.(
                equality({
                  ...syntactic_settings,
                  ignore_parens: true,
                }).
                  exp
              )(
                parse(text),
                parse(printed),
              ),
            );
          },
        [
          ("1 fun y -> 1", "1  fun y -> 1"),
          ("x a fun y -> 1", "x  a  fun y -> 1"),
          ("x a let y = 1 in y", "x  a  let y = 1 in y"),
          ("x a if y then 1 else 2", "x  a  if y then 1 else 2"),
          ("x a 1 + 2", "x  a  1 + 2"),
          ("(fun y -> 1) a", "(fun y -> 1)  a"),
          /* No parentheses: an entry of a tuple type that is a hole may still
             have a label, and one in parentheses has none */
          ("1 : (Int poly t -> ?, a)", "1:(Int  poly t -> ?, a)"),
          /* An operator no form has binds tighter than the dot */
          ("b.c === 1", "b.c === 1"),
          ("1 @@@ fun y -> 1", "1 @@@ fun y -> 1"),
          ("(1 + 2) @@@ 3", "(1 + 2) @@@ 3"),
          ("f(x) @@@ 3", "f(x) @@@ 3"),
          /* Parentheses around a.b would turn it into a type pattern. */
          ("typfun a.b.c + d -> 1", "typfun a.b.c + d -> 1"),
          ("1 : (Int -> Int) @@@ Bool", "1:(Int -> Int) @@@ Bool"),
          /* Terms that have left an ascribed type, which parentheses would make
             types */
          ("1 : rec t -> t + Int", "1:rec t -> t + Int"),
          ("1 : fun x -> 1 -> Int", "1:fun x -> 1 -> Int"),
          ("fun x : Int !: 1 -> 1", "fun x:Int !: 1 -> 1"),
          ("1 : Int -> a !: rec t -> A - A", "1:Int -> a !: rec t -> A - A"),
          ("1 : poly t -> ? - ? + A", "1:poly t -> ? - ? + A"),
          /* and an operator that would leave it */
          ("1 : (a ; b)", "1:(a; b)"),
          ("fun x : Int a + b -> 1", "fun x:Int  a + b -> 1"),
          ("type u : u u = Int in A", "type u:u  u = Int in A"),
        ],
      )
    ),
    test_case(
      "No space between a negative exponent and its argument", `Quick, () =>
      equivalent_to_make_term("1e-5(x)")
    ),
    test_case(
      "A stray `_` in an argument makes no partial application",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let stray = deferral(OutsideAp);
        List.iter(
          ~f=
            ((expected, arg)) => {
              let e = ap(Forward, var("f"), arg);
              let segment =
                ExpToSegment.exp_to_segment(
                  ~ctx=ExpToSegment.in_scope_everywhere,
                  ~settings=ExpToSegment.Settings.editable(~inline=true),
                  e,
                );
              check(
                Alcotest.string,
                expected,
                expected,
                Printer.of_segment(~holes="?", ~refractors=[], segment),
              );
              check(
                Alcotest.bool,
                expected ++ " reads back as itself",
                true,
                Test_Printed.Law.same_reading(e, MakeTerm.go(segment).term),
              );
            },
          [("f((_))", stray), ("f((_, 1))", tuple([stray, int(1)]))],
        );
      },
    ),
    test_case("A literal keeps its parentheses after a dot", `Quick, () =>
      List.iter(
        IdTagged.FreshGrammar.Exp.[
          ("t. (1.5)", float(1.5)),
          /* spelled as a name */
          ("t. (infinity)", float(Float.infinity)),
          ("t. (nan)", float(Float.nan)),
          ("t. (neg_infinity)", float(Float.neg_infinity)),
          ("t. (())", tuple([])),
        ],
        ~f=((expected, e)) =>
        check(
          string,
          expected,
          expected,
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=ExpToSegment.Settings.editable(~inline=true),
              IdTagged.FreshGrammar.(
                Exp.dot(Exp.var("t"), Label.multi_hole([Exp(e)]))
              ),
            ),
          ),
        )
      )
    ),
    /* What stands in place of a label is not evaluated, and keeps the values of
       its names. Compared as text: semantic equality does not look there. */
    test_case(
      "A stuck computed projection shows values, not names", `Quick, () =>
      check(
        string,
        "result",
        "(a=1). (2)",
        shown_result("let x = 2 in (a=1).(x)"),
      )
    ),
    /* Run and stepping show the same labels, even across shadowing. */
    test_case(
      "A computed label keeps the environment where it was written",
      `Quick,
      () => {
        let shown = e => print_seg(exp_to_segment(e));
        let as_shown =
          testable(Fmt.of_to_string(shown), (a, b) =>
            String.equal(shown(a), shown(b))
          );
        List.iter(["", "let x = 1 in "], ~f=outer =>
          List.iter([".(x)", ".a"], ~f=field =>
            Test_Evaluator_Prelude.stepper_agrees(
              ~testable=as_shown,
              outer ++ "let t = ((x)=1, 3) in let x = 2 in t" ++ field,
            )
          )
        );
        check(
          string,
          "a known field of the same tuple can still be projected",
          "3",
          shown_result("let x = 2 in ((x)=1, b=3).b"),
        );
        check(
          string,
          "an entry in the absence of a projection",
          "((2)=1, 3)",
          shown_result("let x = 2 in ((x)=1, 3)"),
        );
      },
    ),
    test_case(
      "An unfinished module keeps its items and member types", `Quick, () =>
      check(
        string,
        "the type declaration and the let",
        "fun y:? -> { type T = Int; let x:Int = y }",
        shown_result("fun y -> { type T = Int; let x : T = y }"),
      )
    ),
    test_case(
      "A chain of arrows is printed in linear time",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let searched = n => {
          let chain =
            List.fold(List.range(0, n), ~init=Typ.int(), ~f=(t, _) =>
              Typ.arrow(Typ.int(), t)
            );
          let before = ExpToSegment.types_searched^;
          let _: Segment.t =
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=ExpToSegment.Settings.editable(~inline=true),
              Exp.asc(Exp.int(1), chain),
            );
          ExpToSegment.types_searched^ - before;
        };
        let (short, long) = (searched(100), searched(200));
        check(
          bool,
          Printf.sprintf(
            "%d searches for 100 arrows, %d for 200",
            short,
            long,
          ),
          true,
          short > 0 && long <= 3 * short,
        );
      },
    ),
    test_case(
      "Module items, and binders in odd places, print whole and bare",
      `Quick,
      () =>
      List.iter(
        ~f=
          ((show_ascriptions, text)) => {
            let e =
              MakeTerm.go(
                Option.value_exn(Parser.to_segment(text, ~root=Exp)),
              ).
                term;
            check(
              Alcotest.string,
              text,
              text,
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings={
                  ...ExpToSegment.Settings.editable(~inline=true),
                  show_ascriptions,
                },
                e,
              )
              |> Printer.of_segment(~holes="?", ~refractors=[]),
            );
          },
        [
          (true, "1:{ type T = A + B(Int); let x:T }"),
          (true, "{ type T = A + B(Int); let x = 1 }"),
          (true, "1:{ let f:Int -> Int; let x:? }"),
          (true, "module M:S = 1 in M"),
          (true, "module M:Void = 1 in M"),
          (true, "type t(a) + u = Int in 1"),
          (true, "type t(a, b) + u = Int in 1"),
          (true, "1:(rec (a, b) -> Int)"),
          (true, "module M:{ let x:Int } = 1 in M"),
          (false, "type S = { let x:Int; type T = Bool } in 1"),
        ],
      )
    ),
    test_case(
      "Malformed signature items parenthesize their pieces",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let e =
          Exp.asc(
            Exp.int(1),
            Language.Typ.fresh(
              Sig(
                Open([
                  Sig.multi_hole([
                    Exp(
                      Exp.bin_op(
                        Int(Times),
                        Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(2)),
                        Exp.int(3),
                      ),
                    ),
                  ]),
                ]),
              ),
            ),
          );
        let printed =
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=ExpToSegment.Settings.editable(~inline=true),
              e,
            ),
          );
        check(string, "preserves grouping", "1:{ (1 + 2) * 3 }", printed);
      },
    ),
    test_case(
      "Malformed module, mpat, and signature items parenthesize pieces and = names",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let strip_grouping_parens =
          Language.Exp.map_term(
            ~f_exp=
              (continue, e) =>
                switch (continue(e)) {
                | { term: Parens(inner), annotation }
                    when !IdTagged.IdTag.is_hole_parens(annotation) => inner
                | e => e
                },
            ~f_typ=
              (continue, t) => {
                let t = continue(t);
                switch (Grammar.written(t)) {
                | { term: Parens(inner), annotation }
                    when !IdTagged.IdTag.is_hole_parens(annotation) => inner
                | _ => t
                };
              },
            ~f_tpat=
              (continue, tp) =>
                switch (continue(tp)) {
                | { term: Parens(inner), annotation }
                    when !IdTagged.IdTag.is_hole_parens(annotation) => inner
                | tp => tp
                },
          );
        let check_reads_back = (label, e: Language.Exp.t) => {
          let printed =
            print_seg(
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings=ExpToSegment.Settings.editable(~inline=true),
                e,
              ),
            );
          let reread =
            Option.value_exn(
              ~message="re-parse failed: " ++ printed,
              Parser.to_term(printed, ~root=Exp),
            );
          check(
            bool,
            label ++ " (" ++ printed ++ ")",
            true,
            Printed.equal.exp(e, reread),
          );
        };
        /* 1. Mod.MultiHole juxtaposing an open `if` before a `let` item */
        let mod_hole =
          Language.Exp.fresh(
            Module([
              Language.Mod.fresh(
                MultiHole([
                  Exp(Exp.if_(Exp.bool(true), Exp.int(1), Exp.int(2))),
                  Mod(
                    Language.Mod.fresh(ModLet(Pat.var("x"), Exp.int(3))),
                  ),
                ]),
              ),
            ]),
          );
        check(
          string,
          "Mod.MultiHole paren_juxtaposed prints parens",
          "{ (if true then 1 else 2)  let x = 3 }",
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=ExpToSegment.Settings.editable(~inline=true),
              mod_hole,
            ),
          ),
        );
        check_reads_back(
          "Mod.MultiHole with unknown operator",
          Option.value_exn(
            Parser.to_term(
              "{ (if true then 1 else 2) === let x = 3 }",
              ~root=Exp,
            ),
          )
          |> strip_grouping_parens,
        );
        /* 2. MPat.MultiHole juxtaposing an open `if` before `x` */
        check_reads_back(
          "MPat.MultiHole paren_juxtaposed",
          Option.value_exn(
            Parser.to_term(
              "module (if true then 1 else 2) x = 1 in 2",
              ~root=Exp,
            ),
          )
          |> strip_grouping_parens,
        );
        /* 3. SigType item_name quoting `===` before `=` */
        check_reads_back(
          "SigType item_name",
          Option.value_exn(
            Parser.to_term("1 : { type (a === b) = Int }", ~root=Exp),
          )
          |> strip_grouping_parens,
        );
        /* 4. MPat.Asc propagating ~in_module to nested Asc */
        check_reads_back(
          "MPat.Asc ~in_module",
          Option.value_exn(
            Parser.to_term("{ module M : (a === b) : Int = 1 }", ~root=Exp),
          )
          |> strip_grouping_parens,
        );
      },
    ),
    /* Every kind of expression and pattern as a piece of a hole: the next
       piece does not end up in a type this one ends in, and what follows a
       type is not read as one. */
    test_case(
      "Whatever piece a hole has, the next one stays a piece",
      `Slow,
      () => {
        open IdTagged.FreshGrammar;
        let parse = (text): Exp.t =>
          Option.value_exn(Parser.to_term(text, ~root=Exp));
        let same = (term, text) =>
          Equality.(
            equality({
              ...syntactic_settings,
              ignore_parens: true,
            }).
              exp
          )(
            term,
            parse(text),
          );
        let differs = (term): option(string) => {
          let printed = print_seg(exp_to_segment(term));
          same(term, printed) ? None : Some(printed);
        };
        let typed = parse("x : A");
        let one = Exp.int(1);
        let pieces =
          List.map(
            ~f=parse,
            [
              "fun x -> y : A",
              "typfun t -> y : A",
              "fix x -> y : A",
              "forall x -> y : A",
              "let x = 1 in y : A",
              "theorem x = 1 in y : A",
              "type t = A in y : A",
              "use A in y : A",
              "eval x in y : A",
              "module M = 1 in y : A",
              "if x then 1 else y : A",
              "1 + y : A",
              "1 :: y : A",
              "x @ y : A",
              "x ... y : A",
              "x |> y : A",
              "?",
              "undefined",
              "^o^",
              "[1]",
              "C",
              "`a b`",
              "^lit",
              "x.a",
              "f(1)",
              "f@<A>",
              "f(_, 1)",
              "test 1 end",
              "hint 1 test 2 end",
              "case 1 | x => 2 end",
              "{ let x = 1 }",
            ],
          );
        let pats =
          List.map(
            ~f=
              text =>
                switch (parse("fun (" ++ text ++ ") -> 1").term) {
                | Fun({ term: Parens(p), _ }, _, _, _) => p
                /* the text above is a function with a pattern in parentheses */
                | _ => Alcotest.fail(text)
                },
            ["x : A", "x :: y : A", "x, y : A", "`a b`", "[x]", "C(x)", "_"],
          );
        /* After another piece a plain text cannot have these: the minus would
           subtract, and parentheses would be an argument. The text with the
           hole marked can. */
        let marked = List.map(~f=parse, ["1; y : A", "- y : A"]);
        check(
          list(string),
          "prints that read back as something else",
          [],
          List.filter_map(
            ~f=differs,
            List.map(marked @ pieces, ~f=e =>
              Exp.(multi_hole([Exp(e), Exp(one)]))
            )
            @ List.map(pieces, ~f=e =>
                Exp.(multi_hole([Exp(typed), Exp(e)]))
              )
            @ List.map(pats, ~f=p =>
                Exp.fn(
                  Pat.multi_hole([Pat(p), Pat(Pat.var("z"))]),
                  one,
                  None,
                  None,
                )
              ),
          ),
        );
        check(
          list(string),
          "prints with the hole marked that read back as something else",
          [],
          List.concat_map(marked, ~f=e =>
            [
              [Language.Grammar.Exp(typed), Exp(e)],
              [Exp(typed), Exp(e), Exp(one)],
            ]
          )
          |> List.map(~f=Exp.multi_hole)
          |> List.filter(~f=e => !Test_Printed.Law.reads_back(e))
          |> List.map(~f=Test_Printed.Law.show),
        );
      },
    ),
    test_case("A sum has a space on both sides of each plus", `Quick, () =>
      List.iter(
        ~f=
          text =>
            check(
              string,
              text,
              "1:(" ++ text ++ ")",
              print_seg(
                exp_to_segment(
                  Option.value_exn(
                    Parser.to_term("1 : (" ++ text ++ ")", ~root=Exp),
                  ),
                ),
              ),
            ),
        [
          "+ B + C(Int) + N",
          "B + C(Int) + N",
          "C(Int) + B + D(Int) + N",
          "+ A + B + C",
        ],
      )
    ),
    test_case(
      "One pattern in a signature stays one item",
      `Quick,
      () => {
        let s = "type t = { let (x y) } in 1";
        /* Start with the bare pattern so the printer has to supply the parens. */
        let e = Test_Menhir.make_term_parse(s);
        let printed = print_seg(exp_to_segment(e));
        check(
          bool,
          printed,
          true,
          String.is_substring(printed, ~substring="let (x  y)"),
        );
        Test_Menhir.alco_check(
          "reread",
          e,
          Test_Menhir.make_term_parse(printed),
        );
      },
    ),
    test_case(
      "A type binder with a single piece keeps its parentheses",
      `Quick,
      () => {
        let s = "type (a) = Int in 1";
        let e = Test_Menhir.make_term_parse(s);
        let printed = print_seg(exp_to_segment(e));
        check(string, s, s, printed);
        Test_Menhir.alco_check(
          "reread",
          e,
          Test_Menhir.make_term_parse(printed),
        );
      },
    ),
    test_case(
      "Insert parentheses at module item boundaries",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let sequence = Exp.seq(Exp.int(1), Exp.int(2));
        let binding = Exp.let_(Pat.var("x"), Exp.int(1), Exp.var("x"));
        let check_item = (item, expected) => {
          let e = Exp.module_([item, Mod.mod_exp(Exp.int(3))]);
          check(string, expected, expected, print_seg(exp_to_segment(e)));
        };
        check_item(Mod.mod_exp(sequence), "{ (1; 2); 3 }");
        check_item(
          Mod.mod_let(
            Pat.var("f"),
            Exp.fn(Pat.var("x"), sequence, None, None),
          ),
          "{ let f = (fun x -> 1; 2); 3 }",
        );
        check_item(Mod.mod_exp(binding), "{ (let x = 1 in x); 3 }");
        check_item(
          Mod.mod_exp(Exp.(tuple_entries([labeled("a", sequence)]))),
          "{ (a=1; 2); 3 }",
        );
        check_item(
          Mod.module_mod(MPat.var("M"), binding),
          "{ module M = let x = 1 in x; 3 }",
        );
        /* A hole's right-hand sequence operand is parenthesized at
           concave-grout precedence (#3094), keeping `;` inside the item. */
        check_item(
          Mod.mod_exp(Exp.multi_hole([Exp(Exp.int(4)), Exp(sequence)])),
          "{ (4  (1; 2)); 3 }",
        );
        /* A `;` in the body of a hole's bare last piece ends no item either. */
        check_item(
          Mod.mod_exp(
            Exp.multi_hole([
              Exp(Exp.int(4)),
              Exp(Exp.fn(Pat.var("x"), sequence, None, None)),
            ]),
          ),
          "{ (4  fun x -> 1; 2); 3 }",
        );
      },
    ),
    test_case(
      "Literals",
      `Quick,
      () => {
        open TempGrammar.Exp;
        check(
          segment,
          "Integer",
          [
            Tile({
              id: Id.invalid,
              // Tok("1") at Exp: op(Exp) mold as before
              form: fst(Form.classify_label(Exp, ["1"])),
              sort: snd(Form.classify_label(Exp, ["1"])),
              shards: [0],
              children: [],
            }),
          ],
          exp_to_segment(int(1)),
        );
        check(
          segment,
          "String",
          [
            Tile({
              id: Id.invalid,
              // Tok(string) at Exp: op(Exp) mold as before
              form: fst(Form.classify_label(Exp, ["\"hello\""])),
              sort: snd(Form.classify_label(Exp, ["\"hello\""])),
              shards: [0],
              children: [],
            }),
          ],
          exp_to_segment(string("hello")),
        );
      },
    ),
    test_case("Negative ints", `Quick, () => {equivalent_to_make_term("-1")}),
    test_case(
      "Negative values group like unary minus",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        /* Starting from source would give us explicit parens. Evaluation
           can put a negative atom in these positions without any. */
        let printed = e => print_seg(exp_to_segment(e));
        let check_exp = (e, expected) => {
          let text = printed(e);
          check(string, "grouping", expected, text);
          let parsed = Test_Evaluator_Prelude.parse_exp(text);
          Test_Menhir.menhir_matches(parsed, text);
          check(string, "stable after parsing", text, printed(parsed));
        };
        check_exp(Exp.(ap(Forward, int(-5), var("x"))), "(-5)(x)");
        check_exp(Exp.asc(Exp.int(-5), Typ.int()), "-5:Int");
        check_exp(Exp.(un_op(Int(Minus), int(-5))), "- -5");
        let zero = Exp.int(0);
        let signed = {
          ...zero,
          annotation: {
            ...zero.annotation,
            lexeme: Some("-0"),
          },
        };
        let negated = Exp.un_op(Int(Minus), signed);
        check_exp(negated, "- -0");
        let settings = {
          ...exp_to_segment_settings,
          parenthesization: Structural,
        };
        check(
          string,
          "the two signs stay separate without inserted parentheses",
          "- -0",
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings,
              negated,
            ),
          ),
        );
        check(
          string,
          "nor does Format join them",
          "- -0",
          print_seg(
            PrettySegment.prettify(
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings,
                negated,
              ),
            ),
          ),
        );
        check_exp(Exp.(ap(Forward, sint(-5), var("x"))), "(-5)(x)");
        check_exp(Exp.asc(Exp.float(-0.0), Typ.float()), "-0.0:Float");
        check_exp(Exp.(bin_op(Int(Minus), int(1), int(-5))), "1 - -5");
        check_exp(Exp.(un_op(SInt(Minus), sint(5))), "-5");
        check_exp(Exp.(un_op(Nat(Minus), nat(Util.Bigint.one))), "-1");
        equivalent_to_make_term("(a= -5)");
      },
    ),
    test_case(
      "A negative pattern groups before its ascription",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let check_pat = (p, t, expected) => {
          let e = Exp.fn(Pat.asc(p, t), Exp.int(1), None, None);
          let text = print_seg(exp_to_segment(e));
          check(string, "pattern", expected, text);
          Test_Menhir.alco_check(
            "editor parse",
            e,
            Test_Evaluator_Prelude.parse_exp(text),
          );
        };
        check_pat(Pat.int(-5), Typ.int(), "fun -5:Int -> 1");
        check_pat(Pat.float(-0.0), Typ.float(), "fun -0.0:Float -> 1");
      },
    ),
    test_case(
      "A negative pattern keeps its minus and its spelling",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        /* Negative SInt patterns split into UnaryMinus + digits like Int/Float */
        let sint_seg =
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            Exp.fn(Pat.sint(-5), Exp.int(1), None, None),
          );
        let pat_tokens =
          switch (sint_seg) {
          | [Tile({ children: [pat_seg], _ }), ..._] =>
            List.filter_map(pat_seg, ~f=p =>
              switch (p) {
              | Piece.Tile(t) => Some(Tile.label(t))
              | _ => None
              }
            )
          | _ => []
          };
        check(
          list(list(string)),
          "Pat.sint(-5) splits minus and digits",
          [["-"], ["5"]],
          pat_tokens,
        );
        /* Editable mode keeps the original zero spelling in `- - 00` */
        let dbl_zero =
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=ExpToSegment.Settings.editable(~inline=true),
              Test_Evaluator_Prelude.parse_exp("fun - - 00 -> 1"),
            ),
          );
        check(string, "keeps -00 spelling", "fun - -00 -> 1", dbl_zero);
      },
    ),
    test_case(
      "Empty Ids on ExpToSegment constructor",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let segment =
          exp_to_segment(
            let_(
              Pat.(
                asc(
                  list_lit([]),
                  Typ.(
                    sum([
                      Variant("Jg", ConstructorMap.empty_variant_ann, None),
                    ])
                  ),
                )
              ),
              empty_hole(),
              empty_hole(),
            ),
          );
        let serialized = print_seg(segment);

        check(
          Alcotest.string,
          "ascribed sum type constructor in pattern",
          "let []:(+ Jg) = ? in ?",
          serialized,
        );
      },
    ),
    test_case(
      "Tuple",
      `Quick,
      () => {
        open TempGrammar.Exp;
        check(
          segment,
          "Unit",
          [
            Tile({
              id: Id.invalid,
              // Tok("()") at Exp: op(Exp) mold as before
              form: fst(Form.classify_label(Exp, ["()"])),
              sort: snd(Form.classify_label(Exp, ["()"])),
              shards: [0],
              children: [],
            }),
          ],
          exp_to_segment(tuple([])),
        );
        check(
          option(segment),
          "2-ary",
          Parser.to_segment("(1, 2)", ~root=Exp),
          Some(exp_to_segment(tuple([int(1), int(2)]))),
        );
      },
    ),
    test_case(
      "Basic Labeled Tuples",
      `Quick,
      () => {
        open TempGrammar.Exp;

        check(
          option(segment),
          "Singleton Labeled",
          Parser.to_segment("(x=1)", ~root=Exp),
          Some(exp_to_segment(tuple_entries([labeled("x", int(1))]))),
        );
        equivalent_to_make_term({|(x=1, y=2)|});
      },
    ),
    /* A hole made of one unknown operator keeps it in every sort. */
    test_case(
      "An unknown operator survives printing in every sort", `Quick, () =>
      List.iter(
        ~f=
          text => {
            let printed =
              print_seg(
                exp_to_segment(
                  Option.value_exn(Parser.to_term(text, ~root=Exp)),
                ),
              );
            check(
              bool,
              text ++ " ⟶ " ++ printed,
              true,
              String.is_substring(printed, ~substring="==="),
            );
          },
        [
          "type a === b = Int in 1",
          "{ module M !=== N = 1 }",
          "1 : { a === b; let x }",
        ],
      )
    ),
    test_case(
      "A label spelled like a form's opening keyword prints quoted", `Quick, () =>
      List.iter(
        ~f=
          kw =>
            check(
              option(segment),
              kw ++ " opens a form, so as a label it keeps its quotes",
              Parser.to_segment("(`" ++ kw ++ "`=1)", ~root=Exp),
              Some(
                exp_to_segment(
                  TempGrammar.Exp.(tuple_entries([labeled(kw, int(1))])),
                ),
              ),
            ),
        ["fix", "typfun", "hide", "eval", "pause", "debug", "use"],
      )
    ),
    test_case("Labels in types with single quotes", `Quick, () => {
      equivalent_to_make_term({|type t = (``=Int, ab=String) in 7|})
    }),
    test_case("Labels in  patterns with single quotes", `Quick, () => {
      equivalent_to_make_term({|fun (``=a, ab=_) -> 3|})
    }),
    /* A name after `.` that isn't a label keeps its parens, and the `let`
       elaboration makes of a module binding prints as one. */
    test_case(
      "Names after a dot keep parentheses unless they are labels",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        module Label = IdTagged.FreshGrammar.Label;
        let project = rhs => dot(var("t"), rhs);
        let check_rhs = (rhs, text, parsed_rhs) => {
          let printed = print_seg(exp_to_segment(project(rhs)));
          check(Alcotest.string, text, text, printed);
          let expected = project(parsed_rhs);
          check(
            option(testable(Exp.pp, Exp.fast_equal)),
            printed,
            Some(expected),
            Parser.to_term(printed, ~root=Exp),
          );
          Test_Menhir.menhir_matches(expected, printed);
        };
        let no_label = e => Label.multi_hole([Exp(e)]);
        let enclosed = e => no_label(parens(e));
        check_rhs(no_label(var("x")), "t. (x)", enclosed(var("x")));
        let c = constructor("C", None);
        check_rhs(no_label(c), "t. (C)", enclosed(c));
        /* Built-ins read back as variables until evaluation resolves them. */
        check_rhs(
          no_label(builtin_fun("float_mod")),
          "t. (float_mod)",
          enclosed(var("float_mod")),
        );
        check_rhs(Label.label("C"), "t.C", Label.label("C"));
        check(
          Alcotest.string,
          "the minus of a literal does not join the dot",
          "t. (-5)",
          print_seg(exp_to_segment(project(no_label(int(-5))))),
        );
        check(
          Alcotest.string,
          "a name in parentheses is no entry's label either",
          "((x)=1)",
          print_seg(
            exp_to_segment(
              tuple_entries([labeled'(no_label(var("x")), int(1))]),
            ),
          ),
        );
      },
    ),
    test_case(
      "An elaborated module binding prints as one",
      `Quick,
      () => {
        let printed =
          print_seg(
            exp_to_segment(
              Test_Evaluator_Prelude.(
                elaborate(parse_exp("module M = 1 in M"))
              ),
            ),
          );
        check(string, "whole binding", "module M = 1 in M", printed);
        Test_Menhir.alco_check(
          "the binder, definition and body read back",
          IdTagged.FreshGrammar.(
            Exp.module_exp(
              MPat.var("M"),
              Exp.int(1),
              Exp.constructor("M", None),
            )
          ),
          Test_Evaluator_Prelude.parse_exp(printed),
        );
      },
    ),
    test_case(
      "An elaborated lowercase module reads back as a module",
      `Quick,
      () => {
        let source = "module m = fun (x:a) -> x in m";
        let printed =
          Test_Evaluator_Prelude.(elaborate(parse_exp(source)))
          |> exp_to_segment
          |> print_seg;
        switch (AtOnce.written_exp(printed).term) {
        | ModuleExp({ term: Var("m"), _ }, _, _) => ()
        | _ =>
          failf(
            "Expected a module binding after printing %s, got %s",
            source,
            printed,
          )
        };
      },
    ),
    test_case(
      "An elaborated recursive module binding hides its fix",
      `Quick,
      () => {
        let printed = hide_fixpoints =>
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings={
                ...exp_to_segment_settings,
                hide_fixpoints,
              },
              Test_Evaluator_Prelude.(
                elaborate(parse_exp("{ module M = fun x -> M(x) }"))
              ),
            ),
          );
        let shows_fix = String.is_substring(~substring="fix ");
        check(bool, "hidden", false, shows_fix(printed(true)));
        check(bool, "shown", true, shows_fix(printed(false)));
      },
    ),
    test_case(
      "A constructor's cast is hidden only if its own type says it all",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let shows_cast = (own, cast) =>
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings={
              ...exp_to_segment_settings,
              show_ascriptions: true,
            },
            Exp.asc(Exp.constructor("A", Some(Some(own))), cast),
          )
          |> print_seg
          |> String.is_substring(~substring=":");
        let to_t = arg => Typ.arrow(arg, Typ.var("T"));
        let unknown = Typ.unknown(Hole(EmptyHole));
        let int = Typ.int();
        check(bool, "same type", false, shows_cast(to_t(int), to_t(int)));
        check(bool, "less", false, shows_cast(to_t(int), to_t(unknown)));
        check(bool, "more", true, shows_cast(to_t(unknown), to_t(int)));
        check(
          bool,
          "another",
          true,
          shows_cast(to_t(int), to_t(Typ.bool())),
        );
      },
    ),
    test_case("Function call with label arguments", `Quick, () => {
      equivalent_to_make_term({|omit_labels((a=1), `a`)|})
    }),
    test_case("Doc page labeled tuple example", `Quick, () => {
      equivalent_to_make_term(
        {|let labeled_tuple = (a=1, b=2.000000, c=true) in let prj_a = labeled_tuple.a in prj_a|},
      )
    }),
    test_case(
      "Match statement",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let segment =
          exp_to_segment(
            match(
              var("x"),
              [
                (Pat.(constructor("A", None)), int(1)),
                (Pat.(constructor("B", None)), int(2)),
              ],
            ),
          );
        let serialized = print_seg(segment);

        check(
          Alcotest.string,
          "Match statement",
          "case x | A => 1| B => 2 end",
          serialized,
        );
      },
    ),
    /* A malformed type can hold an expression. The same print settings apply. */
    test_case(
      "An expression in a type hole prints as it does alone",
      `Quick,
      () => {
        let read = text => Option.value_exn(Parser.to_term(text, ~root=Exp));
        let settings = {
          ...exp_to_segment_settings,
          hide_fixpoints: true,
        };
        let without_ascriptions = {
          ...settings,
          show_ascriptions: false,
        };
        let print = (settings, text) =>
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings,
              read(text),
            ),
          );
        let in_type = e => [
          "type t = test " ++ e ++ " end in 1",
          "type s = { type t = test " ++ e ++ " end } in 1",
          "type s = { let x : test " ++ e ++ " end } in 1",
          "type s = { let (x : test " ++ e ++ " end) } in 1",
          "type s = { let x : { let y : test " ++ e ++ " end } } in 1",
        ];
        List.iter(
          [
            (settings, "let f = fix f -> 1 in f", "let f = 1 in f"),
            (
              without_ascriptions,
              "let (f : Int) = (1 : Int) in f",
              "let (f) = (1) in f",
            ),
          ],
          ~f=((settings, e, alone)) => {
            check(string, e, alone, print(settings, e));
            List.iter(in_type(e), ~f=text =>
              check(
                bool,
                text ++ " prints as " ++ print(settings, text),
                true,
                String.is_substring(print(settings, text), ~substring=alone),
              )
            );
          },
        );
      },
    ),
    /* A singleton tuple has no comma, so its `=` is the one tile that can
       draw a mark on it, as on a value a cast failed on */
    test_case(
      "A labeled singleton tuple's = tile carries the tuple's id",
      `Quick,
      () => {
        let tuple =
          IdTagged.FreshGrammar.Exp.(tuple_entries([labeled("a", int(2))]));
        let hidden_ascription = {
          ...exp_to_segment_settings,
          show_ascriptions: false,
        };
        List.iter(
          [
            ("alone", exp_to_segment(tuple)),
            (
              "under a hidden ascription",
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings=hidden_ascription,
                IdTagged.FreshGrammar.(
                  Exp.asc(
                    tuple,
                    Typ.prod_entries([Typ.labeled("b", Typ.int())]),
                  )
                ),
              ),
            ),
          ],
          ~f=((name, segment)) =>
          check(
            list(string),
            name,
            [Id.to_string(Exp.rep_id(tuple))],
            Segment.ids(segment)
            |> List.filter(~f=Id.equal(Exp.rep_id(tuple)))
            |> List.map(~f=Id.to_string),
          )
        );
      },
    ),
    /* A malformed label, as `x + y` in `(x + y = 1)`, holds terms that
       print with the parentheses they need */
    test_case(
      "A malformed label's terms are parenthesized",
      `Quick,
      () => {
        let sum_times_3 =
          IdTagged.FreshGrammar.Exp.(
            bin_op(
              Int(Times),
              bin_op(Int(Plus), int(1), int(2)),
              int(3),
            )
          );
        let label =
          IdTagged.FreshGrammar.Label.multi_hole([Exp(sum_times_3)]);
        check(
          string,
          "tuple entry",
          "((1 + 2) * 3=4)",
          print_seg(
            exp_to_segment(
              IdTagged.FreshGrammar.Exp.(
                tuple_entries([labeled'(label, int(4))])
              ),
            ),
          ),
        );
        check(
          string,
          "projection",
          "x. ((1 + 2) * 3)",
          print_seg(
            exp_to_segment(
              IdTagged.FreshGrammar.Exp.(dot(var("x"), label)),
            ),
          ),
        );
      },
    ),
    test_case(
      "A label of several terms has grout between them",
      `Quick,
      () => {
        let label =
          IdTagged.FreshGrammar.(
            Label.multi_hole([Exp(Exp.var("a")), Exp(Exp.var("b"))])
          );
        check(
          string,
          "tuple entry",
          "(a  b=1)",
          print_seg(
            exp_to_segment(
              IdTagged.FreshGrammar.Exp.(
                tuple_entries([labeled'(label, int(1))])
              ),
            ),
          ),
        );
      },
    ),
    /* parenthesize descends into labels wherever they are */
    test_case(
      "A malformed label's terms are parenthesized in every position",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let sum_times_3 =
          Exp.(
            bin_op(
              Int(Times),
              bin_op(Int(Plus), int(1), int(2)),
              int(3),
            )
          );
        let bad_label = () => Label.multi_hole([Exp(sum_times_3)]);
        let print_any = any =>
          print_seg(
            ExpToSegment.any_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=exp_to_segment_settings,
              any,
            ),
          );
        check(
          list(string),
          "printed",
          [
            "f((1 + 2) * 3=4, _)",
            "((1 + 2) * 3=x, y)",
            "((1 + 2) * 3=Int, Int)",
            "(a=Int, Int).. ((1 + 2) * 3)",
          ],
          [
            print_seg(
              exp_to_segment(
                IdTagged.fresh(
                  Grammar.DeferredAp(
                    Exp.var("f"),
                    [
                      Exp.labeled'(bad_label(), Exp.int(4)),
                      Unlabeled(Exp.deferral(InAp)),
                    ],
                  ),
                ),
              ),
            ),
            print_any(
              Pat(
                Pat.(
                  tuple_entries([
                    labeled'(bad_label(), var("x")),
                    Unlabeled(var("y")),
                  ])
                ),
              ),
            ),
            print_any(
              Typ(
                Typ.(
                  prod_entries([
                    labeled'(bad_label(), int()),
                    Unlabeled(int()),
                  ])
                ),
              ),
            ),
            print_any(
              Typ(
                Typ.(
                  prod_projection(
                    prod_entries([labeled("a", int()), Unlabeled(int())]),
                    bad_label(),
                  )
                ),
              ),
            ),
          ],
        );
      },
    ),
    /* parenthesize gives a singleton's = its tuple's ids; the = keeps its
       own whitespace and shard mask */
    test_case(
      "A singleton's = keeps its secondary and incomplete mask",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let eq = () => {
          let tag = IdTagged.IdTag.fresh();
          {
            ...tag,
            secondary: (
              [
                {
                  id: Id.mk(),
                  content: Whitespace(" "),
                },
              ],
              [],
            ),
            incomplete: [
              (
                List.hd_exn(tag.ids),
                {
                  present: [0],
                  prefixes: [],
                },
              ),
            ],
          };
        };
        let kept = (eq: IdTagged.IdTag.t, eq': IdTagged.IdTag.t) =>
          IdTagged.IdTag.equal_secondary_runs(eq.secondary, eq'.secondary)
          && IdTagged.IdTag.equal_incomplete_tiles(
               eq.incomplete,
               eq'.incomplete,
             );
        let exp_eq = eq();
        let exp =
          IdTagged.fresh(
            Tuple([Labeled(exp_eq, Label.label("a"), Exp.int(1))]):
                                                                    Grammar.exp_term(
                                                                    IdTagged.IdTag.t,
                                                                    ),
          );
        let pat_eq = eq();
        let pat =
          IdTagged.fresh(
            Tuple([Labeled(pat_eq, Label.label("a"), Pat.var("x"))]):
                                                                    Grammar.pat_term(
                                                                    IdTagged.IdTag.t,
                                                                    ),
          );
        let typ_eq = eq();
        let typ =
          Language.Typ.fresh(
            Prod([Labeled(typ_eq, Label.label("a"), Typ.int())]),
          );
        let eq_of = entries =>
          switch (entries) {
          | [Grammar.Labeled(eq, _, _)] => eq
          | _ => fail("expected one labeled entry")
          };
        let exp_eq' =
          switch (
            ExpToSegment.parenthesize(
              ~parenthesization=exp_to_segment_settings.parenthesization,
              ~show_filters=false,
              ~show_ascriptions=true,
              ~already_paren=true,
              exp,
            ).
              term
          ) {
          | Tuple(entries) => eq_of(entries)
          | _ => fail("expected a tuple")
          };
        let pat_eq' =
          switch (
            ExpToSegment.parenthesize_pat(
              ~parenthesization=exp_to_segment_settings.parenthesization,
              ~show_filters=false,
              ~show_ascriptions=true,
              ~already_paren=true,
              pat,
            ).
              term
          ) {
          | Tuple(entries) => eq_of(entries)
          | _ => fail("expected a tuple pattern")
          };
        let typ_eq' =
          switch (
            Language.Typ.written_term(
              ExpToSegment.parenthesize_typ(
                ~parenthesization=exp_to_segment_settings.parenthesization,
                ~show_filters=false,
                ~show_ascriptions=true,
                ~already_paren=true,
                typ,
              ),
            )
          ) {
          | Prod(entries) => eq_of(entries)
          | _ => fail("expected a product")
          };
        check(
          list(bool),
          "expression, pattern, type",
          [true, true, true],
          [
            kept(exp_eq, exp_eq'),
            kept(pat_eq, pat_eq'),
            kept(typ_eq, typ_eq'),
          ],
        );
      },
    ),
    /* Patterns and types print their singletons the same way */
    test_case(
      "A singleton pattern or type's = tile carries the tuple's id",
      `Quick,
      () => {
        let occurrences = (id, segment) =>
          Segment.ids(segment)
          |> List.filter(~f=Id.equal(id))
          |> List.map(~f=Id.to_string);
        let in_let = (p: Pat.t) =>
          exp_to_segment(
            IdTagged.FreshGrammar.Exp.(let_(p, empty_hole(), var("x"))),
          );
        let labeled_pat =
          IdTagged.FreshGrammar.Pat.(
            tuple_entries([labeled("a", var("x"))])
          );
        let unlabeled_pat = IdTagged.FreshGrammar.Pat.(tuple([var("x")]));
        let labeled_typ =
          IdTagged.FreshGrammar.Typ.(prod_entries([labeled("b", int())]));
        List.iter(
          [
            (
              "labeled pattern",
              Pat.rep_id(labeled_pat),
              in_let(labeled_pat),
            ),
            (
              "unlabeled pattern",
              Pat.rep_id(unlabeled_pat),
              in_let(unlabeled_pat),
            ),
            (
              "labeled type",
              Typ.rep_id(labeled_typ),
              TypToSegment.typ_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings=exp_to_segment_settings,
                labeled_typ,
              ),
            ),
          ],
          ~f=((name, id, segment)) =>
          check(
            list(string),
            name,
            [Id.to_string(id)],
            occurrences(id, segment),
          )
        );
      },
    ),
    test_case(
      "Deferred application",
      `Quick,
      () => {
        let segment =
          IdTagged.FreshGrammar.Exp.(
            exp_to_segment(
              deferred_ap(
                var("string_sub"),
                [string("hello"), int(1), deferral(InAp)],
              ),
            )
          );
        let serialized = print_seg(segment);

        check(
          string,
          "deferral in application",
          {|string_sub("hello", 1, _)|},
          serialized,
        );
      },
    ),
    test_case(
      "Test",
      `Quick,
      () => {
        let segment =
          IdTagged.FreshGrammar.Exp.(exp_to_segment(test(bool(true))));
        let serialized = print_seg(segment);

        check(string, "Test of true", {|test true end|}, serialized);
      },
    ),
    test_case(
      "Filter",
      `Quick,
      () => {
        let segment =
          exp_to_segment(
            IdTagged.FreshGrammar.Exp.(
              filter(
                Filter({
                  pat: int(1),
                  act: (Step, One),
                }),
                int(2),
              )
            ),
          );
        let serialized = print_seg(segment);

        check(string, "Pause", serialized, {|pause 1 in 2|});
      },
    ),
    test_case(
      "Hidden filters do not affect tuple field precedence",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let settings = {
          ...exp_to_segment_settings,
          show_filters: false,
        };
        let field =
          filter(
            Filter({
              pat: int(1),
              act: (Step, One),
            }),
            int(2),
          );
        check(
          Alcotest.string,
          "filter body",
          "(2, 3)",
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings,
              tuple([field, int(3)]),
            ),
          ),
        );
      },
    ),
    test_case(
      "Right associativity",
      `Quick,
      () => {
        check(
          string,
          "No parens",
          print_seg(
            exp_to_segment(
              IdTagged.FreshGrammar.Exp.(
                bin_op(
                  Int(Power),
                  int(2),
                  bin_op(Int(Power), int(3), int(4)),
                )
              ),
            ),
          ),
          {|2 ** 3 ** 4|},
        );
        check(
          string,
          "Parens",
          print_seg(
            exp_to_segment(
              IdTagged.FreshGrammar.Exp.(
                bin_op(
                  Int(Power),
                  bin_op(Int(Power), int(2), int(3)),
                  int(4),
                )
              ),
            ),
          ),
          {|(2 ** 3) ** 4|},
        );
        check(
          string,
          "Arrow types",
          print_seg(
            exp_to_segment(
              IdTagged.FreshGrammar.(
                Exp.ty_alias(
                  TPat.(var("x")),
                  Typ.(arrow(arrow(int(), bool()), var("x"))),
                  Exp.(int(1)),
                )
              ),
            ),
          ),
          {|type x = (Int -> Bool) -> x in 1|},
        );
      },
    ),
    /* The stepper substitutes into a module's items, so their operands need
       the same parentheses as anywhere else. */
    test_case(
      "Module items are parenthesized",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let sum = Exp.(bin_op(Int(Plus), int(3), int(3)));
        let m =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), sum),
            Mod.mod_let(
              Pat.var("y"),
              Exp.(bin_op(Int(Times), sum, int(2))),
            ),
          ]);
        check(
          string,
          "An item's operand",
          {|{ let x = 3 + 3; let y = (3 + 3) * 2 }|},
          print_seg(exp_to_segment(m)),
        );
        check(
          string,
          "A module needs no parentheses of its own",
          {|module M = { let x = 3 + 3; let y = (3 + 3) * 2 } in M|},
          print_seg(
            exp_to_segment(Exp.(let_(Pat.var("M"), m, var("M")))),
          ),
        );
      },
    ),
    /* Evaluation binds a module item's value as a ModVal under the
       module's name. */
    test_case(
      "An evaluated module item prints as a module item",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let inner = Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]);
        let m =
          Exp.module_([
            Language.Mod.fresh(ModVal("N", inner)),
            Language.Mod.fresh(ModVal("y", Exp.int(2))),
          ]);
        let printed = print_seg(exp_to_segment(m));
        check(
          string,
          "printed",
          {|{ module N = { let x = 1 }; let y = 2 }|},
          printed,
        );
        check(
          bool,
          "parses as a module item",
          true,
          switch (Parser.to_term(printed, ~root=Exp)) {
          | Some({ term: Module([{ term: ModuleMod(_), _ }, _]), _ }) =>
            true
          | _ => false
          },
        );
        /* and is the same module (2493/F20) */
        check(
          bool,
          "parses back to an equal module",
          true,
          Parser.to_term(printed, ~root=Exp)
          |> Option.value_map(~default=false, ~f=parsed =>
               Language.Exp.fast_equal(parsed, m)
             ),
        );
      },
    ),
    test_case("Unit type", `Quick, () => {
      check(
        string,
        "Unit type",
        "()",
        print_seg(
          TypToSegment.typ_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=exp_to_segment_settings,
            IdTagged.FreshGrammar.Typ.prod([]),
          ),
        ),
      )
    }),
    test_case("Void type (empty sum) prints as Void", `Quick, () => {
      check(
        string,
        "Void type",
        "Void",
        print_seg(
          TypToSegment.typ_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=exp_to_segment_settings,
            IdTagged.FreshGrammar.Typ.sum([]),
          ),
        ),
      )
    }),
    /* Normalizing writes out what the name in `+ (S) + C` stands for. */
    test_case(
      "A sum's entry that is a sum has parentheses",
      `Quick,
      () => {
        let variant = c =>
          ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, None);
        IdTagged.FreshGrammar.Typ.(
          check(
            Alcotest.string,
            "a sum in a sum",
            "+ (+ A + B) + C",
            print_seg(
              TypToSegment.typ_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings=exp_to_segment_settings,
                sum([
                  BadEntry(sum([variant("A"), variant("B")])),
                  variant("C"),
                ]),
              ),
            ),
          )
        );
      },
    ),
    test_case("Void type round-trips through MakeTerm", `Quick, () => {
      type_equivalent_to_make_term("Void")
    }),
    test_case("Cons followed by negation", `Quick, () =>
      equivalent_to_make_term({|"":: - a|})
    ),
    test_case(
      "Negation binds tighter than ascription",
      `Quick,
      () => {
        let print = e =>
          print_seg(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=exp_to_segment_settings,
              e,
            ),
          );
        IdTagged.FreshGrammar.(
          {
            check(
              string,
              "asc of neg: no parens",
              "- x:Int",
              print(
                Exp.asc(Exp.un_op(Int(Minus), Exp.var("x")), Typ.int()),
              ),
            );
            check(
              string,
              "neg of asc: parens",
              "- (x:Int)",
              print(
                Exp.un_op(Int(Minus), Exp.asc(Exp.var("x"), Typ.int())),
              ),
            );
          }
        );
      },
    ),
    test_case("Function call", `Quick, () => {
      equivalent_to_make_term("a(1, 2)")
    }),
    test_case(
      "Rul term prints its content",
      `Quick,
      () => {
        /* any_to_pretty used to print Rul as a bare convex grout,
           destroying the rules' content */
        let rul: Language.Rul.t =
          IdTagged.FreshGrammar.(
            IdTagged.fresh(
              Grammar.Rules(
                Exp.int(1),
                [(Pat.constructor("A", None), Exp.int(2))],
              ),
            )
          );
        let seg =
          ExpToSegment.any_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=exp_to_segment_settings,
            Rul(rul),
          );
        check(string, "rule content", "1 | A => 2", print_seg(seg));
      },
    ),
    test_case("Shard provenance reaches term annotations", `Quick, () => {
      switch (Parser.to_segment("let x = 1 ", ~root=Exp)) {
      | None => Alcotest.fail("parse failed")
      | Some(seg) =>
        let result =
          CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
        let masks =
          CanonicalCompletion.masks_of_records(result.shard_records);
        let term = MakeTerm.go_impl(~masks, result.completed_seg).term;
        /* The completed root should be a Let whose annotation records
           the let tile with originally-present shards [0, 1] */
        let found =
          term.annotation.incomplete
          |> List.exists(~f=((_, mask: IdTagged.IdTag.incomplete_mask)) =>
               List.equal(Int.equal, mask.present, [0, 1])
             );
        check(bool, "let tile provenance recorded", true, found);
      }
    }),
    test_case("Unit pattern", `Quick, () => {
      check(
        string,
        "Unit pattern",
        "()",
        print_seg(
          ExpToSegment.any_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=exp_to_segment_settings,
            Pat(IdTagged.FreshGrammar.Pat.tuple([])),
          ),
        ),
      )
    }),
    test_case(
      "Nested reverse application no parens",
      `Quick,
      () => {
        let segment =
          Parser.to_term("1 |> 2 |> 3", ~root=Exp)
          |> Option.value_exn
          |> exp_to_segment;
        let serialized = print_seg(segment);

        check(
          string,
          "Nested reverse application",
          "1 |> 2 |> 3",
          serialized,
        );
      },
    ),
    test_case(
      "Float literal negation preserves signed zero",
      `Quick,
      () => {
        open Test_Evaluator_Prelude;
        let printed =
          parse_exp("-0.0") |> elaborate |> exp_to_segment |> print_seg;
        check(string, "unary minus", "-0.0", printed);
        check(
          dhexp_typ,
          "negative zero survives reloading",
          IdTagged.FreshGrammar.Exp.float(-0.0),
          parse_and_evaluate(printed),
        );
      },
    ),
    test_case(
      "Float negation is a unary minus on a literal",
      `Quick,
      () => {
        /* MakeTerm parses a unary - as Int(Minus), which Statics makes
           Float(Minus) again for an operand like this one */
        let seg =
          exp_to_segment(
            IdTagged.FreshGrammar.Exp.(un_op(Float(Minus), float(3.14))),
          );
        let serialized = print_seg(seg);
        check(string, "Float negation text", "-3.14", serialized);
      },
    ),
    test_case("Float negation in a module's members (#2554)", `Quick, () =>
      List.iter(
        [("1.0", "-1.0"), ("y", "(-0.0 -. y)")],
        ~f=((operand, negated)) => {
          open IdTagged.FreshGrammar;
          let operand =
            String.equal(operand, "y") ? Exp.var("y") : Exp.float(1.0);
          let e =
            Exp.(
              bin_op(Float(Plus), var("x"), un_op(Float(Minus), operand))
            );
          let text = "x +. " ++ negated;
          let prints = (expected, e) =>
            check(string, expected, expected, print_seg(exp_to_segment(e)));
          prints(
            "{ let f = " ++ text ++ "; " ++ text ++ " }",
            Exp.module_([Mod.mod_let(Pat.var("f"), e), Mod.mod_exp(e)]),
          );
          prints(
            "{ module N = " ++ text ++ " }",
            Exp.module_([Mod.module_mod(MPat.var("N"), e)]),
          );
          prints(
            "module M = " ++ text ++ " in " ++ text,
            Exp.module_exp(MPat.var("M"), e, e),
          );
        },
      )
    ),
    test_case(
      "a member's definition keeps the parentheses it needs",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let printed = def =>
          print_seg(
            exp_to_segment(
              Exp.module_([
                Mod.mod_let(Pat.var("x"), def),
                Mod.mod_exp(Exp.int(3)),
              ]),
            ),
          );
        let sequence = Exp.seq(Exp.int(1), Exp.int(2));
        let two_members = "{ let x = (1; 2); 3 }";
        check(string, "added", two_members, printed(sequence));
        check(
          string,
          "written",
          two_members,
          printed(Exp.parens(sequence)),
        );
      },
    ),
    test_case(
      "a negated float beside another member is a subtraction, as alone",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let negated = Exp.un_op(Float(Minus), Exp.var("y"));
        let printed = item =>
          print_seg(exp_to_segment(Exp.module_([item])));
        /* `- y` would read as an integer's negation. */
        let subtraction = "{ -0.0 -. y }";
        check(
          string,
          "beside another member",
          subtraction,
          printed(Mod.multi_hole([Exp(negated)])),
        );
        check(string, "alone", subtraction, printed(Mod.mod_exp(negated)));
      },
    ),
    test_case("Float negation of a hole keeps its type", `Quick, () =>
      check(
        string,
        "explicit float subtraction",
        "-0.0 -. ?",
        print_seg(
          exp_to_segment(
            IdTagged.FreshGrammar.Exp.(un_op(Float(Minus), empty_hole())),
          ),
        ),
      )
    ),
    test_case("Dot operator on float", `Quick, () => {
      check(
        string,
        "",
        {|1.23 . (4.56)|},
        print_seg(
          exp_to_segment(
            IdTagged.FreshGrammar.(
              Exp.dot(
                Exp.float(1.23),
                Label.multi_hole([Exp(Exp.float(4.56))]),
              )
            ),
          ),
        ),
      )
    }),
    test_case(
      "A projected module or signature literal hugs its dot", `Quick, () =>
      List.iter(
        ~f=
          ((source, expected)) =>
            switch (Parser.to_term(source, ~root=Exp)) {
            | Some(term) =>
              check(
                string,
                source,
                expected,
                print_seg(exp_to_segment(term)),
              )
            | None => Alcotest.fail("Failed to parse " ++ source)
            },
        [
          ("{ let x = 1 }.x", "{ let x = 1 }.x"),
          ("{}.x", "{}.x"),
          ("1 : { type T = Int }..T", "1:{ type T = Int }..T"),
        ],
      )
    ),
    /* A type path binds tighter than `->` and `,`, as in the Menhir
       grammar (#2493/F51) */
    test_case("ProdProjection - in a function type", `Quick, () => {
      type_equivalent_to_make_term("a.T -> a.b.T")
    }),
    test_case("ProdProjection - in a tuple type", `Quick, () => {
      type_equivalent_to_make_term("(a.T, a.b.T)")
    }),
    test_case("ProdProjection - basic product type", `Quick, () => {
      type_equivalent_to_make_term("(a=Int, b=String).a")
    }),
    test_case("ProdProjection - empty label", `Quick, () => {
      type_equivalent_to_make_term("(``=Int).``")
    }),
    test_case("ProdProjection - non-ASCII quoted label", `Quick, () => {
      /* The Typ-sort decoder used to slice quoted labels with a byte offset
       * and a grapheme length, truncating any label with a non-ASCII
       * character into invalid UTF-8. Spaces keep this one quoted; a bare
       * `café` is a name now, so it prints unquoted (next case). */
      type_equivalent_to_make_term(
        "(`café au lait`=Int).`café au lait`",
      )
    }),
    test_case("ProdProjection - Unicode name as label", `Quick, () => {
      /* Names take Unicode, so this label needs no quoting. */
      type_equivalent_to_make_term(
        "(café=Int).café",
      )
    }),
    test_case("ProdProjection - label with spaces", `Quick, () => {
      type_equivalent_to_make_term(
        "(`label with spaces`=Int).`label with spaces`",
      )
    }),
    test_case("ProdProjection - type variable", `Quick, () => {
      type_equivalent_to_make_term("t.a")
    }),
    test_case("ProdExtension - product types", `Quick, () => {
      type_equivalent_to_make_term("(a=Int) ... (b=String)")
    }),
    test_case("ProdExtension - type variables", `Quick, () => {
      type_equivalent_to_make_term("t ... u")
    }),
    test_case("ProdExtension - with special labels", `Quick, () => {
      type_equivalent_to_make_term(
        "(``=Int) ... (`label with spaces`=String)",
      )
    }),
    test_case("Singleton unlabeled tuple", `Quick, () =>
      check(
        string,
        "Singleton unlabeled tuple",
        "(_=1)",
        print_seg(
          exp_to_segment(IdTagged.FreshGrammar.Exp.(tuple([int(1)]))),
        ),
      )
    ),
    test_case("Singleton unlabeled tuple type", `Quick, () =>
      check(
        string,
        "Singleton unlabeled tuple type",
        "(_=Int)",
        print_seg(
          TypToSegment.typ_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=exp_to_segment_settings,
            IdTagged.FreshGrammar.Typ.(prod([int()])),
          ),
        ),
      )
    ),
  ],
);

/* Round-trip tests: Segment → Term → Segment
      These tests verify that secondary (whitespace/comments) is preserved
      when converting between segments and terms using PreserveExact mode.
      See plans/secondary-in-terms-v2.md for design details.

      TODO: Coverage gaps to address:
      - TupleExtension (...): Text roundtrip works but segment comparison fails
        due to mold precedence differences (see commented test below)
      - MultiHole: Partially tested via grout tests, but could use explicit tests
      - Invalid: Error syntax handling
      - Deferral: Partial application placeholders (_)
      - DynamicErrorHole: Runtime error markers (not parseable from text)
      - Closure: Runtime closures (not parseable from text)
   */

let exp_to_segment_roundtrip_settings: ExpToSegment.Settings.t = {
  secondary: PreserveExact,
  parenthesization: Structural, /* Don't add defensive parens for round-tripping */
  label_format: QuoteWhenNecessary, /* Only quote labels that need it */
  inline: true, /* ignored when secondary = PreserveExact */
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: true,
  show_unknown_as_hole: true,
  use_literal_lexemes: true,
  hole_tiles: false,
  show_implicit_quantifiers: true,
  cut_types: false,
  project_tables: false,
};

/* The tag owns its mask tiles. Sums also hold the masks of their
   constructors, which have no separate place to store them. */
let check_mask_owners = term => {
  let owners =
    lazy({
      let owners = ref(Id.Map.empty);
      let f_typ = (continue, ty: Typ.t) => {
        switch (Typ.written_term(ty)) {
        | Sum(entries) =>
          List.iter(
            entries,
            ~f=
              fun
              | Variant(_, { ids: [_, ap, ..._], _ }, Some(_)) =>
                owners :=
                  Id.Map.set(
                    owners^,
                    ~key=ap,
                    ~data=Grammar.written(ty).annotation,
                  )
              /* Only applied variants carry an application tile whose mask
                 lives on the enclosing sum. */
              | Variant(_, { ids: [] | [_], _ }, Some(_))
              | Variant(_, _, None)
              | BadEntry(_) => (),
          )
        /* Listed so a new type form that owns child masks updates this check. */
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | List(_)
        | Arrow(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Deferral
        | Prod(_)
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | TypeMember(_)
        | Path(_) => ()
        };
        continue(ty);
      };
      ignore(Exp.map_term(~f_typ, term));
      owners^;
    });
  Exp.each_tag(
    (tag: IdTagged.IdTag.t) =>
      List.iter(tag.incomplete, ~f=((id, _)) =>
        if (!List.mem(tag.ids, id, ~equal=Id.equal)
            && !
                 Option.exists(
                   Id.Map.find(Lazy.force(owners), id),
                   ~f=phys_equal(tag),
                 )) {
          failf("Mask for %s is on the wrong tag", Id.to_string(id));
        }
      ),
    term,
  );
};

let exp_to_segment_roundtrip = term => {
  check_mask_owners(term);
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=exp_to_segment_roundtrip_settings,
    term,
  );
};

/* Keep the written layout through completion, including around holes. */
let written_term = input =>
  Parser.to_segment(input, ~root=Exp) |> Option.map(~f=AtOnce.written);

/* Text-only roundtrip: for forms with known segment-level infidelities
   (drv printers hardcode child sorts, e.g. Truth printed at Drv Prop where
   the parser molded it Drv Exp) where secondary preservation is still
   worth pinning. */
let roundtrip_text_test = (name: string, input: string) =>
  test_case(name, `Quick, () => {
    switch (written_term(input)) {
    | Some(term) =>
      let input2 = print_seg(exp_to_segment_roundtrip(term));
      check(string, {|Round-trip text|}, input, input2);
    | None => Alcotest.fail({|Failed to parse|})
    }
  });

/* Test that a string round-trips through segment → term → segment */
/* known_equiv_gap: strict mod-grout equivalence finding not yet fixed —
   an explicit worklist, not an acceptance. Empty as of 2026-07-02: the
   original families (TupleExtension, DeferredAp comma id, quoted
   labels) are all fixed. */
let roundtrip_test = (~known_equiv_gap=false, name: string, input: string) =>
  test_case(name, `Quick, () => {
    switch (Parser.to_segment(input, ~root=Exp)) {
    | Some(seg) =>
      /* term from the SAME parse — a second Parser.to_term call would
         mint fresh ids and defeat the strict equivalence check */
      let term = MakeTerm.go(seg).term;
      let seg' = exp_to_segment_roundtrip(term);
      let input' = print_seg(seg');
      check(string, {|Round-trip text|}, input, input');
      check(segment, {|Round-trip segments|}, seg, seg');
      if (!known_equiv_gap) {
        check(
          bool,
          {|Round-trip equiv (strict mod grout)|},
          true,
          Segment.equiv_mod_grout(seg, seg'),
        );
      };
    | None => Alcotest.fail({|Failed to parse|})
    }
  });

/* Tile ids must survive the roundtrip. The `segment` testable is
   id-ignoring, so id-fidelity regressions (e.g. the sum ctor-ap id swap)
   need this explicit check. Grout/secondary ids are excluded: grout is
   ephemeral by design. */
let rec tile_ids = (seg: Segment.t): list(string) =>
  seg
  |> List.concat_map(~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) =>
         [Tile.token(t, 0) ++ ":" ++ Id.to_string(t.id)]
         @ List.concat_map(~f=tile_ids, t.children)
       | Secondary(_)
       | Grout(_) => []
       | Projector(pr) => ["PROJ:" ++ Id.to_string(pr.id)]
       }
     );

let roundtrip_ids_test = (name: string, input: string) =>
  test_case(name, `Quick, () => {
    /* Term must come from the SAME parse as the reference segment —
       Parser.to_term would re-parse and mint entirely fresh ids. */
    switch (Parser.to_segment(input, ~root=Exp)) {
    | Some(seg) =>
      let term = MakeTerm.go(seg).term;
      let seg' = exp_to_segment_roundtrip(term);
      check(
        list(string),
        {|Round-trip tile ids|},
        tile_ids(seg),
        tile_ids(seg'),
      );
    | _ => Alcotest.fail({|Failed to parse|})
    }
  });

let roundtrip_tests = (
  "Secondary Round-Trip",
  [
    test_case(
      "A missing item separator stays out and leaves later tile ids in place",
      `Quick,
      () =>
      List.iter(
        [
          "1 : { let x y; let z }",
          "{ let x = 1 ?; let z = 1 }",
          "{ module M = 1 ?; module N = 2 }",
          "{ let x = 1 ^w^; let z = 1; let y = 2 }",
        ],
        ~f=text => {
          let seg = Option.value_exn(Parser.to_segment(text, ~root=Exp));
          let term = AtOnce.written(seg);
          let printed = exp_to_segment_roundtrip(term);
          let semis = seg =>
            List.filter(tile_ids(seg), ~f=String.is_prefix(~prefix=";:"));
          check(
            int,
            "written separators",
            String.count(text, ~f=Char.equal(';')),
            List.length(semis(seg)),
          );
          check(list(string), text, semis(seg), semis(printed));
        },
      )
    ),
    /* Simple atoms */
    roundtrip_test({|Integer literal|}, {|42|}),
    roundtrip_test("Type binder in parentheses", "type (a) = Int in a"),
    roundtrip_test(
      "Type function's binder in parentheses",
      "typfun (a) -> 1",
    ),
    roundtrip_test(
      "Bound type's binders in parentheses",
      "fun x : (poly (a) -> rec (b) -> a) -> x",
    ),
    /* Lexeme preservation: non-canonical spellings and hole tokens
       survive via IdTag.lexeme (audit classes B and A4) */
    roundtrip_test({|Int: leading zeros|}, {|007|}),
    roundtrip_test({|Float: short|}, {|3.14|}),
    roundtrip_test({|Float: exponent|}, {|1e3|}),
    roundtrip_test({|Float: trailing dot|}, {|2.|}),
    roundtrip_test({|Explicit hole|}, {|?|}),
    roundtrip_test({|Explicit hole operand|}, {|1 + ?|}),
    roundtrip_test({|LLM hole|}, {|1 + ??|}),
    roundtrip_test({|Float pattern|}, {|fun 3.14 -> 1|}),
    /* A negative literal pattern folds the minus into the literal and
       keeps the space after it and the literal's spelling (#2968). Text
       only: the folded atom reprints as one `-1` token, not `-` `1`. */
    roundtrip_text_test(
      {|Negative int pattern|},
      {|case 0 | -1 => 1 | _ => 0 end|},
    ),
    roundtrip_text_test(
      {|Negative float pattern|},
      {|case 0. | -1.5 => 1 | _ => 0 end|},
    ),
    roundtrip_text_test({|Negative pattern: spaced|}, {|fun  -1  -> 1|}),
    roundtrip_text_test({|Negative pattern: tuple|}, {|fun (-1, -2.) -> 1|}),
    roundtrip_text_test({|Negative pattern: list|}, {|fun [-1, -2] -> 1|}),
    roundtrip_text_test(
      {|Negative pattern: spellings|},
      {|fun (-1.50, -1e3, -0x10) -> 1|},
    ),
    roundtrip_text_test(
      {|Negative pattern: annotated|},
      {|fun -1 : Int -> 1|},
    ),
    /* A6.4 (2897/F10) prints a negative literal pattern back as its minus
       and literal tiles, preserving the gap between them on roundtrip. */
    roundtrip_test({|Negative pattern: gap after minus|}, {|fun - 1 -> 1|}),
    roundtrip_test(
      {|Negative pattern: gap after minus in list|},
      {|fun [-1, - 2] -> 1|},
    ),
    /* The minus and literal form one atom. Until #2967 it has no
       place for the fold around just its digits. Keep both gaps. */
    test_case("Negative folded pattern", `Quick, () =>
      switch (written_term("case 0 | - ^^fold(1) => 1 | _ => 0 end")) {
      | Some(term) =>
        check(
          string,
          "spacing around the digits",
          "case 0 | - 1 => 1 | _ => 0 end",
          print_seg(exp_to_segment_roundtrip(term)),
        )
      | None => Alcotest.fail("Failed to parse folded pattern")
      }
    ),
    roundtrip_test({|Label: unnecessary backticks|}, {|(`a`=1)|}),
    roundtrip_test({|Label: backticked dot|}, {|x.`a`|}),
    roundtrip_test({|Label: backticked pat|}, {|fun (`a`=x) -> x|}),
    roundtrip_test({|Label: backticked typ|}, {|1 : (`a`=Int)|}),
    roundtrip_test({|Label: an expression|}, {|(x + y = 1)|}),
    /* A `?` and a dropped hole print the same text, so count `?` tiles */
    test_case({|Label: an explicit hole keeps its ?|}, `Quick, () =>
      switch (Parser.to_term({|(? = 1)|}, ~root=Exp)) {
      | Some(term) =>
        let rec holes = (seg: Segment.t): int =>
          List.sum(
            (module Int),
            seg,
            ~f=
              fun
              | Piece.Tile(t) =>
                (List.equal(String.equal, Tile.label(t), ["?"]) ? 1 : 0)
                + List.sum((module Int), t.children, ~f=holes)
              | Grout(_)
              | Secondary(_)
              | Projector(_) => 0,
          );
        check(int, "? tiles", 1, holes(exp_to_segment_roundtrip(term)));
      | None => fail("Failed to parse")
      }
    ),
    /* Unknown infix operators survive as MultiHole + op lexeme */
    roundtrip_test({|Unknown op|}, {|1 @@@ 2|}),
    roundtrip_test({|Unknown op: chained|}, {|1 @@@ 2 @@@ 3|}),
    roundtrip_test({|Unknown op: spaced|}, {|1  @@@  2|}),
    roundtrip_test({|Unknown op: one character|}, {|1 % 2|}),
    roundtrip_test({|Unknown op: one character, chained|}, {|1 % 2 % 3|}),
    roundtrip_test({|Negative int|}, {|-42|}),
    roundtrip_test({|Variable|}, {|x|}),
    roundtrip_test({|String literal|}, {|"hello"|}),
    roundtrip_test({|Float literal|}, {|3.140000|}),
    roundtrip_test({|Boolean literal|}, {|true|}),
    /* Binary operations */
    roundtrip_test({|Binary op: standard spacing|}, {|1 + 2|}),
    roundtrip_test({|Binary op: no spaces|}, {|1+2|}),
    roundtrip_test({|Binary op: extra spaces|}, {|1  +  2|}),
    /* Chained binary operations - tests selective collection */
    roundtrip_test({|Binary op: chained standard|}, {|1 + 2 + 3|}),
    roundtrip_test({|Binary op: chained compact|}, {|1+2+3|}),
    roundtrip_test({|Binary op: chained mixed|}, {|1 +2+ 3|}),
    roundtrip_test({|Binary op: chained 4 terms|}, {|1 + 2 + 3 + 4|}),
    /* Pipeline (|>) — Ap(Reverse). Left-associative, so chained pipes
       must round-trip without gaining parens. */
    roundtrip_test({|Pipeline: simple|}, {|x |> f|}),
    roundtrip_test({|Pipeline: chained|}, {|x |> f |> g|}),
    roundtrip_test({|Pipeline: chained 4 terms|}, {|x |> f |> g |> h|}),
    /* Prefix operators */
    roundtrip_test({|Prefix: negation|}, {|-x|}),
    roundtrip_test({|Prefix: negation with space|}, {|- x|}),
    roundtrip_test({|Prefix: not|}, {|!x|}),
    roundtrip_test({|Prefix: not with space|}, {|! x|}),
    /* Mixed prefix and binary */
    roundtrip_test({|Mixed: prefix then binary|}, {|-x + y|}),
    roundtrip_test({|Mixed: binary then prefix|}, {|x + -y|}),
    roundtrip_test({|Mixed: not and binary|}, {|!x && y|}),
    roundtrip_test({|Mixed: complex prefix/binary|}, {|a + !b * -c|}),
    /* Let expressions */
    roundtrip_test({|Let: standard|}, {|let x = 1 in x|}),
    roundtrip_test({|Let: compact|}, {|let x=1 in x|}),
    roundtrip_test({|Let: newline in body|}, {|let x = 1 in
x|}),
    roundtrip_test(
      {|Let: nested standard|},
      {|let x = 1 in let y = 2 in x + y|},
    ),
    roundtrip_test({|Let: nested compact|}, {|let x=1 in let y=2 in x+y|}),
    /* Multiline let expressions */
    roundtrip_test({|Let: multiline def|}, {|let x =
1 in x|}),
    roundtrip_test({|Let: multiline full|}, {|let x =
1
in
x|}),
    /* Tuples */
    roundtrip_test({|Tuple: standard|}, {|(1, 2, 3)|}),
    roundtrip_test({|Tuple: compact|}, {|(1,2,3)|}),
    roundtrip_test({|Tuple: extra spaces|}, {|(1 , 2 , 3)|}),
    roundtrip_test({|Tuple: unit|}, {|()|}),
    roundtrip_test({|Tuple: spaces before commas|}, {|(1 , 2)|}),
    /* Labeled tuples */
    roundtrip_test({|LabeledTuple: standard|}, {|(a=1, b=2)|}),
    roundtrip_test({|LabeledTuple: compact|}, {|(a=1,b=2)|}),
    roundtrip_test({|LabeledTuple: mixed|}, {|(1, a=2, 3)|}),
    /* Projections */
    roundtrip_test({|Projection: simple|}, {|x.a|}),
    roundtrip_test({|Projection: before operator|}, {|x.a == 1|}),
    roundtrip_test({|Projection: before operator spaced|}, {|x.a  ==  1|}),
    roundtrip_test({|Projection: before in|}, {|let y = x.a in y|}),
    /* Function with labeled patterns */
    roundtrip_test({|FunLabeled: simple|}, {|fun name=n -> n|}),
    roundtrip_test({|FunLabeled: spaced|}, {|fun name=n, age=a -> n|}),
    /* List literals */
    roundtrip_test({|List: standard|}, {|[1, 2, 3]|}),
    roundtrip_test({|List: compact|}, {|[1,2,3]|}),
    roundtrip_test({|List: empty|}, {|[]|}),
    roundtrip_test({|List: spaces before commas|}, {|[1 , 2 , 3]|}),
    /* Cons operator (::) */
    roundtrip_test({|Cons: simple|}, {|1 :: []|}),
    roundtrip_test({|Cons: chained|}, {|1 :: 2 :: []|}),
    roundtrip_test({|Cons: compact|}, {|1::[]|}),
    /* List concatenation (@) */
    roundtrip_test({|ListConcat: simple|}, {|[1] @ [2]|}),
    roundtrip_test({|ListConcat: compact|}, {|[1]@[2]|}),
    roundtrip_test({|ListConcat: spaced|}, {|[1]  @  [2]|}),
    /* Sequence (;) */
    roundtrip_test({|Seq: simple|}, {|1; 2|}),
    roundtrip_test({|Seq: compact|}, {|1;2|}),
    roundtrip_test({|Seq: chained|}, {|1; 2; 3|}),
    /* Constructors */
    roundtrip_test({|Constructor: nullary|}, {|None|}),
    roundtrip_test({|Constructor: with arg|}, {|Some(1)|}),
    roundtrip_test({|Constructor: spaced arg|}, {|Some( 1 )|}),
    /* Tuple extension (...) */
    roundtrip_test({|TupleExtension: simple|}, {|(a=1) ... (b=2)|}),
    roundtrip_test({|TupleExtension: compact|}, {|(a=1)...(b=2)|}),
    /* Functions */
    roundtrip_test({|Function: standard|}, {|fun x -> x|}),
    roundtrip_test({|Function: compact|}, {|fun x->x|}),
    roundtrip_test({|Function: with body spaces|}, {|fun x ->  x|}),
    roundtrip_test({|Function: multiline body|}, {|fun x ->
x|}),
    /* Case expressions */
    roundtrip_test({|Case: single line|}, {|case x | A => 1 end|}),
    roundtrip_test(
      {|Case: multiple clauses|},
      {|case x | A => 1| B => 2 end|},
    ),
    roundtrip_test({|Case: multiline|}, {|case x
| A => 1
| B => 2
end|}),
    /* Type annotations */
    roundtrip_test({|Ascription: standard|}, {|1:Int|}),
    roundtrip_test({|Ascription: with spaces|}, {|1 : Int|}),
    /* Type aliases */
    roundtrip_test({|Type alias: standard|}, {|type t = Int in 1|}),
    roundtrip_test({|Type alias: compact|}, {|type t=Int in 1|}),
    roundtrip_test({|Type alias: multiline|}, {|type t = Int in
1|}),
    /* If expressions */
    roundtrip_test({|If: standard|}, {|if true then 1 else 2|}),
    roundtrip_test({|If: compact|}, {|if true then 1 else 2|}),
    roundtrip_test({|If: multiline|}, {|if true
then 1
else 2|}),
    /* Nested expressions */
    roundtrip_test({|Nested: parens|}, {|((1 + 2))|}),
    roundtrip_test(
      {|Nested: complex standard|},
      {|let f = fun x -> x + 1 in f(42)|},
    ),
    roundtrip_test(
      {|Nested: complex compact|},
      {|let f=fun x->x+1 in f(42)|},
    ),
    roundtrip_test({|Nested: deeply nested ops|}, {|((1 + 2) * (3 - 4))|}),
    /* Application */
    roundtrip_test({|Application: standard|}, {|f(x)|}),
    /* Nullary ap is a distinct single-token postfix form, flagged by
       IdTagged.IdTag.nullary_ap on the Tuple([]) arg — must not print as f(()) */
    roundtrip_test({|Application: nullary|}, {|f()|}),
    roundtrip_test({|Application: nullary in pattern|}, {|fun C() -> 1|}),
    roundtrip_test({|Application: literal unit arg|}, {|f(())|}),
    roundtrip_test({|Application: multiple args|}, {|f(x, y, z)|}),
    roundtrip_test({|Deferred Application: standard|}, {|f(_ , y)|}),
    roundtrip_test(
      {|Deferred Application: with extra spaces|},
      {|f( _  , y )|},
    ),
    /* Complex mixed expressions */
    roundtrip_test(
      {|Complex: let with binop body|},
      {|let x = 1 + 2 in x * 3|},
    ),
    roundtrip_test({|Complex: function returning binop|}, {|fun x -> x + 1|}),
    roundtrip_test(
      {|Complex: if with binop|},
      {|if x > 0 then x + 1 else x - 1|},
    ),
    /* Multiline complex */
    roundtrip_test(
      {|Complex: multiline let chain|},
      {|let x = 1 in
let y = 2 in
x + y|},
    ),
    roundtrip_test(
      {|Complex: multiline function|},
      {|let f = fun x ->
  x + 1
in f(42)|},
    ),
    /* Sum types - now supported with ConstructorMap.variant_ann storing secondary */
    roundtrip_test({|Sum type: single constructor|}, {|type T = +A in T|}),
    roundtrip_test({|Sum type: two constructors|}, {|type T = +A + B in T|}),
    roundtrip_test({|Sum type: with args|}, {|type T = +A(Int) + B in T|}),
    roundtrip_text_test(
      {|Sum type: a grouped operand is not a constructor argument|},
      {|type T = + A === (Int) in 1|},
    ),
    roundtrip_ids_test(
      {|Sum type: ctor-ap ids stable|},
      {|type T = +A(Int) + B in T|},
    ),
    roundtrip_ids_test(
      {|Ids stable: let/fun/case|},
      {|let f = fun x -> case x | A => 1 end in f(2)|},
    ),
    roundtrip_test(
      {|Sum type: labeled payload|},
      {|type T = +A(a=Int, b=Bool) + B in T|},
    ),
    roundtrip_test(
      {|Labeled type arguments|},
      {|let x : Either(a=Int, b=Bool) = L(3) in f@<a=Int, b=Bool>|},
    ),
    roundtrip_test(
      {|Explicitly unlabeled type argument|},
      {|let x : Either(_=Int, b=Bool) = L(3) in x|},
    ),
    roundtrip_ids_test(
      {|Labeled type arguments: ids stable|},
      {|let x : Either(a=Int, b=Bool) = L(3) in f@<a=Int, b=Bool>|},
    ),
    roundtrip_test({|Sum type: spaced|}, {|type T = + A + B in T|}),
    roundtrip_test({|Sum type: compact|}, {|type T = +A+B in T|}),
    /* Bare sums: the parse's id count distinguishes `A + B` from
       `+A + B` (n-1 separator ids vs n with the leading + tile) */
    roundtrip_test({|Sum type: no leading prefix|}, {|type T = A + B in T|}),
    roundtrip_test(
      {|Sum type: no leading prefix, args|},
      {|type T = A(Int) + B in T|},
    ),
    /* Filter expressions (hide/eval/pause/debug ... in) and unquote ($) */
    roundtrip_test({|Filter: hide|}, {|hide 1 in 2|}),
    roundtrip_test({|Filter: hide spaced|}, {|hide 1  in  2|}),
    roundtrip_test({|Filter: eval|}, {|eval 1 in 2|}),
    roundtrip_test({|Filter: eval spaced|}, {|eval 1  in  2|}),
    roundtrip_test({|Filter: pause|}, {|pause 1 in 2|}),
    roundtrip_test({|Filter: pause spaced|}, {|pause 1  in  2|}),
    roundtrip_test({|Filter: debug|}, {|debug 1 in 2|}),
    roundtrip_test({|Filter: debug spaced|}, {|debug 1  in  2|}),
    /* Drv (of_* end) forms: drv builders/printers thread secondary; without
       this, PreserveExact printed glommed unparseable text (of_propTruthend) */
    roundtrip_text_test({|Drv: of_prop|}, {|of_prop Truth end|}),
    roundtrip_text_test(
      {|Drv: a quoted name|},
      {|of_alfa_exp fun $p : $t -> $x end|},
    ),
    roundtrip_text_test(
      {|Drv: of_alfa_exp spaced|},
      {|of_alfa_exp 1  +  2 end|},
    ),
    roundtrip_text_test({|Drv: of_ctx L|}, {|of_ctx L(x) end|}),
    roundtrip_text_test(
      {|Drv: of_ctx comment L|},
      {|of_ctx#(note)#L(x) end|},
    ),
    roundtrip_text_test(
      {|Drv: of_alfa_exp R snd|},
      {|of_alfa_exp R(1).snd end|},
    ),
    roundtrip_text_test(
      {|Drv: of_alfa_exp fst comment|},
      {|of_alfa_exp x. #(note)# fst end|},
    ),
    roundtrip_text_test(
      {|Drv: of_alfa_exp roll/unroll|},
      {|of_alfa_exp unroll(roll(1)) end|},
    ),
    roundtrip_text_test({|Drv: of_alfa_pat L|}, {|of_alfa_pat L(x) end|}),
    roundtrip_text_test({|Drv: of_alfa_pat R|}, {|of_alfa_pat R(x) end|}),
    roundtrip_text_test(
      {|Drv: surrounding comments|},
      {|#(before)# of_ctx L(x) end #after|},
    ),
    roundtrip_test(
      {|QuotedLabel: label needing quotes (has dash)|},
      {|(`the-answer`=42)|},
    ),
    roundtrip_test(
      {|QuotedLabel: with spaces works|},
      {|(`hello world`=42)|},
    ),
    roundtrip_test({|QuotedLabel: empty works|}, {|(``=1)|}),
    /* Keywords pass Token.is_var but can't lex as identifiers in label
       position, so they must keep their backticks (#2512). */
    roundtrip_test({|QuotedLabel: keyword label in exp|}, {|(`type`=3)|}),
    roundtrip_test(
      {|QuotedLabel: keyword label in projection|},
      {|let t = (`fun`=3) in t.`fun`|},
    ),
    roundtrip_test(
      {|QuotedLabel: keyword label in pattern|},
      {|fun `let`=n -> n|},
    ),
    roundtrip_test(
      {|QuotedLabel: keyword label in type|},
      {|let t : (`if`=Int) = (`if`=1) in t|},
    ),
    /* Float power operator (**.) */
    roundtrip_test({|FPower: standard|}, {|2.0 **. 3.0|}),
    roundtrip_test({|FPower: compact|}, {|2.0**.3.0|}),
    roundtrip_test({|FPower: extra spaces|}, {|2.0  **.  3.0|}),
    /* Test expressions (test ... end) */
    roundtrip_test({|Test: simple|}, {|test true end|}),
    roundtrip_test({|Test: with expression|}, {|test 1 == 1 end|}),
    roundtrip_test({|Test: spaced|}, {|test  true  end|}),
    roundtrip_test({|Test: multiline|}, {|test
true
end|}),
    /* Hinted test expressions (hint ... test ... end) */
    roundtrip_test({|HintedTest: simple|}, {|hint 1 test true end|}),
    roundtrip_test({|HintedTest: spaced|}, {|hint  1  test  true  end|}),
    /* Fix expressions (fix ... ->) */
    roundtrip_test({|Fix: simple|}, {|fix f -> f|}),
    roundtrip_test({|Fix: with body|}, {|fix f -> f(1)|}),
    roundtrip_test({|Fix: spaced|}, {|fix f  ->  f|}),
    roundtrip_test({|Fix: compact|}, {|fix f->f|}),
    roundtrip_test(
      "parameterized module with spaces",
      "module M  @< a , b >(X : S(a)) (x:b) : R = x in M",
    ),
    /* TypFun expressions (typfun ... ->) */
    roundtrip_test({|TypFun: simple|}, {|typfun a -> 1|}),
    /* TypFun with typed body has defensive parens issue (type after :) - same as rec/poly */
    roundtrip_test({|TypFun: spaced|}, {|typfun a  ->  1|}),
    roundtrip_test({|TypFun: compact|}, {|typfun a->1|}),
    roundtrip_test({|TypFun: compact binder list|}, {|typfun a,b->1|}),
    roundtrip_test({|TypFun: spaced binder list|}, {|typfun a , b -> 1|}),
    roundtrip_test(
      {|TyAlias: compact parameter list|},
      {|type T(a,b) = a in 1|},
    ),
    /* TypAp expressions (f @<Int>) */
    roundtrip_test({|TypAp: simple|}, {|f@<Int>|}),
    roundtrip_test({|TypAp: with spaces|}, {|f  @<  Int  >|}),
    /* forall expression */
    roundtrip_test({|Forall: simple|}, {|forall a -> 1|}),
    roundtrip_test({|Forall: with spaces|}, {|forall a  ->  1|}),
    roundtrip_test({|Forall: compact|}, {|forall a->1|}),
    /* Use expressions (use ... in) */
    roundtrip_test({|Use: simple|}, {|use Nat in 1|}),
    roundtrip_test({|Use: spaced|}, {|use Nat  in  1|}),
    roundtrip_test({|Use: compact|}, {|use Nat in 1|}),
    /* Theorem expressions (theorem ... = ... in) */
    roundtrip_test({|Theorem: simple|}, {|theorem x = 1 in x|}),
    roundtrip_test({|Theorem: spaced|}, {|theorem x  =  1  in  x|}),
    roundtrip_test({|Theorem: compact|}, {|theorem x=1 in x|}),
    /* Module expressions: empty module roundtrip */
    roundtrip_test({|Module: empty|}, {|{}|}),
    /* Module text round-trip tests */
    roundtrip_test({|Module: single let|}, {|{ let x = 1 }|}),
    roundtrip_test({|Module: multiple lets|}, {|{ let x = 1; let y = 2 }|}),
    roundtrip_test({|Module: compact spacing|}, {|{let x = 1}|}),
    /* Bare-expression items: ModExp shares its rep id with the inner exp;
       these caught a double-emission of the shared secondary. */
    roundtrip_test({|Module: bare exp item|}, {|{ 1 }|}),
    roundtrip_test({|Module: bare exp items|}, {|{ 1; 2 }|}),
    roundtrip_test({|Module: let then bare exp|}, {|{ let x = 1; x }|}),
    /* The item's expression run ends at the invalid token; the `:` after
       it still leads into a type. */
    roundtrip_test(
      {|Module: ascription after an invalid token|},
      {|{ let x = ^w^:Void }|},
    ),
    roundtrip_test({|Module: ascribed bare exp item|}, {|{ 1; x:Int; 2 }|}),
    roundtrip_test(
      {|Module: function item|},
      {|{ fun (x, y) -> x; fun x : Int -> x }|},
    ),
    /* The kept parens are the postfix ones the source has. */
    roundtrip_test({|Type hole: applied name|}, {|1 : A(Int)|}),
    roundtrip_test({|Type alias: applied name|}, {|type T = A(Int) in 1|}),
    roundtrip_test({|Module: hole binder|}, {|{ module ? = 1 }|}),
    roundtrip_test({|Module: invalid binder|}, {|{ module 42 = 1 }|}),
    /* Text only: the editor molds the `M` inside the parentheses at MPat,
       and the term records only the expression. */
    roundtrip_text_test(
      {|Module: parenthesized binder|},
      {|{ module (M) = 1 }|},
    ),
    roundtrip_text_test(
      {|Module expression: parenthesized binder|},
      {|module (M) = 1 in M|},
    ),
    roundtrip_text_test(
      {|Module: unit in place of a binder|},
      {|{ module () = 1 }|},
    ),
    roundtrip_text_test(
      {|Module: parenthesized parameter with an explicit hole for its name|},
      {|{ module ?(M) = 1 }|},
    ),
    roundtrip_test(
      {|Module expression: LLM hole binder|},
      {|module ?? = 1 in 2|},
    ),
    roundtrip_test({|Module: explicit hole item|}, {|{ let x = 1; ? }|}),
    roundtrip_test({|Signature: explicit hole item|}, {|1 : { let x; ? }|}),
    roundtrip_test({|Signature: only an explicit hole|}, {|1 : { ? }|}),
    roundtrip_test({|Module expression: hole binder|}, {|module ? = 1 in 2|}),
    roundtrip_test(
      {|Module expression: ascribed hole binder|},
      {|module ?:Int = 1 in 2|},
    ),
    roundtrip_test(
      {|Module: with type alias|},
      {|{ type T = Int; let x = 1 }|},
    ),
    /* ModuleExp round-trip tests */
    roundtrip_test({|ModuleExp: basic|}, {|module M = { let x = 1 } in M|}),
    roundtrip_test(
      {|ModuleExp: with sig annotation|},
      {|module M : { let x : Int } = { let x = 1 } in M|},
    ),
    roundtrip_test(
      {|ModuleExp: nested module keyword|},
      {|module M = { module N = { let x = 1 } } in M|},
    ),
    roundtrip_test({|ModuleExp: hole binder|}, {|module ? = 1 in 2|}),
    roundtrip_test({|ModuleExp: LLM hole binder|}, {|module ?? = 1 in 2|}),
    test_case("ModuleExp: an empty binder prints as grout", `Quick, () =>
      check(
        string,
        "printed",
        "module \xc2\xbf = 1 in 2",
        Printer.of_segment(
          ~holes="\xc2\xbf",
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            IdTagged.FreshGrammar.(
              Exp.(module_exp(MPat.empty_hole(), int(1), int(2)))
            ),
          ),
        ),
      )
    ),
    /* Module: with module keyword item */
    roundtrip_test(
      {|Module: module keyword item|},
      {|{ module Inner = { let x = 1 } }|},
    ),
    /* Sig text round-trip tests */
    roundtrip_test(
      {|Sig: single let|},
      {|let m : { let x : Int } = { let x = 1 } in m|},
    ),
    roundtrip_test(
      {|Sig: multiple lets|},
      {|let m : { let x : Int; let y : Bool } = { let x = 1; let y = true } in m|},
    ),
    roundtrip_test(
      {|Sig: module|},
      {|let m : { module Inner : { let x : Int }; let y : Int } = { module Inner = { let x = 1 }; let y = 2 } in m|},
    ),
    roundtrip_test(
      {|Sig: module without a signature|},
      {|type S = { module Inner; let y : Int } in 1|},
    ),
    roundtrip_test(
      {|Sig: type member|},
      {|let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m|},
    ),
    roundtrip_test(
      {|Sig: abstract type member|},
      {|type S = { type T(a); let x : T(Int); type U } in 1|},
    ),
    roundtrip_test(
      {|Sig: module member|},
      {|let m : { module Inner : { let x : Int } } = { module Inner = { let x = 1 } } in m|},
    ),
    roundtrip_test(
      {|Sig: invalid number|},
      {|type S = { let x : Int; 5 } in 1|},
    ),
    roundtrip_test(
      {|Sig: invalid name|},
      {|type S = { let x : Int; y } in 1|},
    ),
  ],
);

/* ============================================================================
   ROUND-TRIP TESTING: SCOPE AND LIMITATIONS
   See plans/secondary-in-terms-v2.md for full details.
   ============================================================================

   === OUT OF SCOPE (not testing) ===

   Projectors and related display features:
   - Projectors/Refractors (^^projector_name syntax)
   - LivelitName (^livelit) - part of projector/livelit system

   Legacy/experimental syntax:
   - BlockExp ({...}) - preliminary syntax for probe user study
   - LogicalOrLegacy (\/) - legacy OR syntax

   === REMAINING WORK (needs investigation) ===

   - Grout (convex and concave) - secondary preservation unclear
   - Explicit holes (`?`) - special handling in MakeTerm, may need adjustment
   - LLMHole (??...??) - similar concerns to explicit holes

   === CONFIGURABLE BEHAVIOR (addressed via settings) ===

   Defensive Parenthesization (Settings.parenthesization):
   - Defensive: Adds parens for forms like rec/poly after `:` because they
     share low precedence with their `->` trailing delimiter.
     Examples: `1 : rec t -> t` becomes `1 :( rec t -> t)`
   - Structural: Only emits parens that exist in the term structure.
     Used for round-tripping where defensive parens would break exact preservation.
   Note: `forall` is expression-level only; `poly` is the type-level equivalent.

   Label Quoting (Settings.label_format):
   - QuoteWhenNecessary: Only adds backticks for non-identifiers (original behavior)
   - AlwaysQuote: Always adds backticks to labels (for round-tripping)

   ============================================================================ */

/* Tests for forms that previously had defensive parenthesization issues.
   With parenthesization: Structural, these now round-trip correctly. */
let roundtrip_defensive_paren_tests = (
  "Round-Trip: Defensive Parenthesization Forms",
  [
    roundtrip_test("Comment in a function's parens", "( #( c )# fun x -> x )"),
    roundtrip_test("Space in a fixpoint's parens", "( fix f -> f )"),
    /* What can't be a label is molded with what is around it. */
    roundtrip_test("Braces as a label in a type", "x @<? . {}>"),
    roundtrip_test("Number as a label in a pattern", "fun (3=x) -> x"),
    roundtrip_test("Number as a fact's name", "theorem - 007 = true in 0"),
    roundtrip_test(
      "Whitespace around a misplaced pattern",
      "theorem  #( a )# - #( b )# 1.50 #( c )# = true in 0",
    ),
    roundtrip_test("String as a label in a pattern", {|fun ("s"=x) -> x|}),
    /* Rec types after type annotation - previously got wrapped in parens
       with Defensive mode. With Structural mode, round-trips correctly. */
    roundtrip_test({|Rec type after ascription|}, {|1 : rec t -> t|}),
    roundtrip_test({|Rec type spaced|}, {|1  :  rec t -> t|}),
    /* Poly types after type annotation - same issue as rec. */
    roundtrip_test({|Poly type after ascription|}, {|1 : poly a -> a|}),
    roundtrip_test({|Poly type spaced|}, {|1  :  poly a -> a|}),
    /* Note: `forall` is expression-level only (exp forall pat -> exp).
       The type-level construct is `poly` (type poly tpat -> typ). */
    /* Nested rec/poly types */
    roundtrip_test({|Nested rec types|}, {|1 : rec t -> rec u -> (t, u)|}),
    test_case(
      "An invalid face in a type needs no parentheses of its own",
      `Quick,
      () => {
        module Fresh = IdTagged.FreshGrammar;
        let face = Fresh.Typ.unknown(Hole(Invalid("^w^")));
        let check_type = (t, expected) => {
          let e =
            Fresh.Exp.ty_alias(Fresh.TPat.var("R"), t, Fresh.Exp.int(1));
          let text = print_seg(exp_to_segment(e));
          check(string, "alias", "type R = " ++ expected ++ " in 1", text);
          let actual = Parser.to_term(text, ~root=Exp) |> Option.value_exn;
          let eq =
            Equality.(
              equality({
                ...syntactic_settings,
                ignore_parens: true,
              })
            );
          check(bool, "editor round trip", true, eq.exp(e, actual));
        };
        open Fresh.Typ;
        check_type(arrow(face, int()), "^w^ -> Int");
        check_type(arrow(parens(face), int()), "(^w^) -> Int");
        check_type(prod([face, int()]), "(^w^, Int)");
        check_type(
          arrow(int(), prod_extension(face, int())),
          "Int -> (^w^ ... Int)",
        );
        check_type(sum([ConstructorMap.BadEntry(face)]), "+ ^w^");
      },
    ),
  ],
);

/* Larger program round-trip tests with comments, formatting, and multi-line structure.
   These verify that secondary-in-terms handles complex nested expressions correctly. */
let roundtrip_larger_programs = (
  "Round-Trip: Larger Programs",
  [
    /* Factorial with comments and formatting */
    roundtrip_test(
      {|Factorial: single line|},
      {|let fact = fun n -> if n <= 0 then 1 else n * fact(n - 1) in fact(5)|},
    ),
    roundtrip_test(
      {|Factorial: multiline|},
      {|let fact = fun n ->
  if n <= 0
  then 1
  else n * fact(n - 1)
in fact(5)|},
    ),
    roundtrip_test(
      {|Factorial: with comments|},
      {|#recursive factorial
let fact = fun n ->
  #base case
  if n <= 0
  then 1
  #recursive case
  else n * fact(n - 1)
in fact(5)|},
    ),
    /* Fibonacci with double line breaks */
    roundtrip_test(
      {|Fibonacci: single line|},
      {|let fib = fun n -> if n <= 1 then n else fib(n - 1) + fib(n - 2) in fib(10)|},
    ),
    roundtrip_test(
      {|Fibonacci: multiline with double breaks|},
      {|let fib = fun n ->
  if n <= 1
  then n
  else fib(n - 1) + fib(n - 2)


in fib(10)|},
    ),
    roundtrip_test(
      {|Fibonacci: commented|},
      {|#fibonacci sequence
let fib = fun n ->
  if n <= 1 then n
  else fib(n - 1) + fib(n - 2)
in
#compute 10th fibonacci number
fib(10)|},
    ),
    /* List map with case expression */
    roundtrip_test(
      {|Map: single line|},
      {|let map = fun f -> fun xs -> case xs | [] => [] | hd::tl => f(hd)::map(f)(tl) end in map(fun x -> x + 1)([1, 2, 3])|},
    ),
    roundtrip_test(
      {|Map: multiline case|},
      {|let map = fun f -> fun xs ->
  case xs
  | [] => []
  | hd::tl => f(hd)::map(f)(tl)
  end
in map(fun x -> x + 1)([1, 2, 3])|},
    ),
    roundtrip_test(
      {|Map: with comments|},
      {|#map a function over a list
let map = fun f -> fun xs ->
  case xs
  | [] => []  #empty list base case
  | hd::tl => f(hd)::map(f)(tl)  #recursive case
  end
in
#increment each element
map(fun x -> x + 1)([1, 2, 3])|},
    ),
    /* Fold with multiple function arguments */
    roundtrip_test(
      {|Fold: single line|},
      {|let fold = fun f -> fun acc -> fun xs -> case xs | [] => acc | hd::tl => fold(f)(f(acc, hd))(tl) end in fold(fun (a, b) -> a + b)(0)([1, 2, 3, 4, 5])|},
    ),
    roundtrip_test(
      {|Fold: multiline|},
      {|let fold = fun f -> fun acc -> fun xs ->
  case xs
  | [] => acc
  | hd::tl => fold(f)(f(acc, hd))(tl)
  end

in fold(fun (a, b) -> a + b)(0)([1, 2, 3, 4, 5])|},
    ),
    roundtrip_test(
      {|Fold: heavily commented|},
      {|#left fold over a list

let fold = fun f ->  #combining function
  fun acc ->  #initial accumulator
  fun xs ->  #list to fold
    case xs
    | [] => acc
    | hd::tl => fold(f)(f(acc, hd))(tl)
    end

in
#sum a list of numbers
fold(fun (a, b) -> a + b)(0)([1, 2, 3, 4, 5])|},
    ),
    /* Filter with nested if */
    roundtrip_test(
      {|Filter: single line|},
      {|let filter = fun p -> fun xs -> case xs | [] => [] | hd::tl => if p(hd) then hd::filter(p)(tl) else filter(p)(tl) end in filter(fun x -> x > 2)([1, 2, 3, 4])|},
    ),
    roundtrip_test(
      {|Filter: multiline|},
      {|let filter = fun p -> fun xs ->
  case xs
  | [] => []
  | hd::tl =>
    if p(hd)
    then hd::filter(p)(tl)
    else filter(p)(tl)
  end
in filter(fun x -> x > 2)([1, 2, 3, 4])|},
    ),
    /* Multiple let bindings with various spacing */
    roundtrip_test(
      {|Multiple lets: compact|},
      {|let a=1 in let b=2 in let c=3 in a+b+c|},
    ),
    roundtrip_test(
      {|Multiple lets: spaced|},
      {|let a = 1 in
let b = 2 in
let c = 3 in
a + b + c|},
    ),
    roundtrip_test(
      {|Multiple lets: double breaks|},
      {|let a = 1 in

let b = 2 in

let c = 3 in

a + b + c|},
    ),
    roundtrip_test(
      {|Multiple lets: with comments|},
      {|#first binding
let a = 1 in
#second binding
let b = 2 in
#third binding
let c = 3 in
#result
a + b + c|},
    ),
    /* Nested functions and applications */
    roundtrip_test(
      {|Nested: compose|},
      {|let compose = fun f -> fun g -> fun x -> f(g(x))
in
let double = fun x -> x * 2 in
let inc = fun x -> x + 1 in
compose(double)(inc)(5)|},
    ),
    roundtrip_test(
      {|Nested: curried application|},
      {|let add = fun a -> fun b -> fun c -> a + b + c
in
let add5 = add(5)
in
let add5and10 = add5(10)
in
add5and10(15)|},
    ),
    /* Type annotations with formatting */
    roundtrip_test(
      {|Typed: multiline function|},
      {|let id : poly a -> a -> a = typfun a ->
  fun x -> x
in id @<Int>(42)|},
    ),
    /* Complex nested structure */
    roundtrip_test(
      {|Complex: deeply nested|},
      {|let result =
  let x = 1 + 2 in
  let y =
    let z = x * 3 in
    z + 4
  in
  y * 5
in result|},
    ),
    roundtrip_test(
      {|Complex: mixed constructs|},
      {|#a complex example with multiple constructs

let process = fun data ->
  #extract and transform
  let filtered = filter(fun x -> x > 0)(data) in
  let doubled = map(fun x -> x * 2)(filtered) in

  #aggregate
  fold(fun (acc, x) -> acc + x)(0)(doubled)

in process([1, -2, 3, -4, 5])|},
    ),
  ],
);

/* ============================================================================
   GROUT ROUND-TRIP TESTS

   Grout represents incomplete/erroneous syntax:
   - Convex grout: EmptyHole - represents an empty/missing expression
   - Concave grout: MultiHole - represents multiple disconnected pieces

   Round-trip path: Term → ExpToSegment → Segment → MakeTerm → Term

   Key behaviors verified:
   1. EmptyHole produces convex Grout, which parses back to EmptyHole
   2. MultiHole produces elements with concave Grout between them
   3. Consecutive concave grouts combine into a single MultiHole (chainable)
   4. Secondary (whitespace) is preserved around grout pieces
   ============================================================================ */

/* String-to-string grout tests: parse strings, verify round-trip preserves text.

   Note: We only compare text, not segments, because Parser produces Tile({label: ["?"]})
   for explicit holes while ExpToSegment produces Grout({shape: Convex}). These are
   semantically equivalent but structurally different.

   Important: These tests require whitespace between tokens (e.g., "1 2" not "12").
   While the segment data structure technically allows tiles to be directly adjacent
   with no intervening grout, this cannot occur in the editor - adjacent tiles would
   immediately glom together into a single token. Since grout is internally inserted
   by the parser/regrouter (not explicitly typed by users), we print it as empty string
   to achieve true string round-tripping. The whitespace in the input string is what
   prevents tokens from merging and allows the parser to recognize separate tiles. */
let roundtrip_grout_text_test = (name: string, input: string) =>
  test_case(name, `Quick, () => {
    switch (written_term(input)) {
    | Some(term) =>
      /* Print grout as empty string so it doesn't appear in output.
         This achieves true string round-tripping since grout is internally
         inserted, not explicitly typed by users. */
      let print_seg_grout =
        Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);
      let seg' = exp_to_segment_roundtrip(term);
      let output = print_seg_grout(seg');
      check(string, {|Round-trip text|}, input, output);
    | None => Alcotest.fail({|Failed to parse|})
    }
  });

/* Roundtrip for INCOMPLETE inputs via the canonical-completion path:
   visible segment -> complete (recording shard provenance) -> term ->
   print (strip pass truncates completed tiles back to original shards).
   Text compared with grout hidden on both sides (regrout normalizes). */
let check_incomplete_roundtrip = (~mold_sorts=true, seg: Segment.t): unit => {
  let result = CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
  let masks = CanonicalCompletion.masks_of_records(result.shard_records);
  let term = MakeTerm.go_impl(~masks, result.completed_seg).term;
  let seg2 = exp_to_segment_roundtrip(term);
  let print_g =
    Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);
  check(
    string,
    "roundtrip text (grout hidden)",
    print_g(seg),
    print_g(seg2),
  );
  /* id fidelity: the visible tiles keep their ids through completion,
     parsing, printing, and stripping */
  check(list(string), "roundtrip tile ids", tile_ids(seg), tile_ids(seg2));
  check(
    bool,
    "roundtrip equiv (mod grout)",
    true,
    Segment.equiv_mod_grout(~mold_sorts, seg, seg2),
  );
};

/* ~mold_sorts=false is for a stranded prefix op outside an expression:
   `!` only has an expression mold, so its operand parses, and reprints,
   at sort Exp, while the original tile has the sort of its position. */
let roundtrip_incomplete_test =
    (~speed_level=`Quick, ~mold_sorts=true, name: string, input: string) =>
  test_case(name, speed_level, () => {
    switch (Parser.to_segment(input, ~root=Exp)) {
    | None => Alcotest.fail("parse failed")
    | Some(seg) => check_incomplete_roundtrip(~mold_sorts, seg)
    }
  });

let result_display_test =
  test_case(
    "Result display: hole flavor, canonical literals, stuck ops",
    `Quick,
    () => {
      /* Mirror the browser result pipeline: evaluate, replace_all_ids (as
         evaluate_and_limit does), print with of_core display settings. */
      let display = (e: Language.Exp.t) =>
        print_seg(
          PrettySegment.prettify(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=
                ExpToSegment.Settings.of_core(~inline=false, CoreSettings.on),
              e,
            ),
          ),
        );
      let run = src =>
        Test_Evaluator_Prelude.(evaluate(elaborate(parse_exp(src))))
        |> Language.Exp.replace_all_ids;
      /* hole flavor survives evaluation and re-idding (B8) */
      check(string, "explicit hole", "1 + ?", display(run("1 + ?")));
      check(string, "llm hole", "1 + ??", display(run("1 + ??")));
      /* hole flavor also survives VarLookup's fast_copy */
      check(
        string,
        "hole via lookup",
        "??",
        display(run("let x = ?? in x")),
      );
      /* unknown ops are stuck, not evaluated-to-last (B9) */
      check(string, "stuck op", "1 @@@ 2", display(run("1 @@@ 2")));
      /* plain juxtaposition (no op lexeme) keeps eval-to-last semantics */
      check(
        string,
        "juxtaposition evals to last",
        "2",
        display(run("1 2")),
      );
      check(
        string,
        "juxtaposition chain evals to last",
        "3",
        display(run("1 2 3")),
      );
      /* literals canonicalize consistently in result views (B7) */
      check(
        string,
        "literal via let",
        "7",
        display(run("let x = 007 in x")),
      );
      check(string, "literal direct", "7", display(run("007")));
    },
  );

let roundtrip_incomplete_tests = (
  "Round-Trip: Incomplete (completion provenance)",
  [
    result_display_test,
    roundtrip_incomplete_test(
      "Unclosed parentheses in a quotation",
      "of_alfa_exp (1 end",
    ),
    roundtrip_incomplete_test("type parameters missing closer", "let id@<"),
    roundtrip_incomplete_test(
      "module parameter missing closer",
      "module M@<a>(",
    ),
    roundtrip_incomplete_test(
      "broken parameter list",
      "let f@<a b>(x) = x in f",
    ),
    roundtrip_incomplete_test({|Let missing in|}, {|let x = 1 |}),
    roundtrip_incomplete_test({|If missing else|}, {|if true then 1 |}),
    roundtrip_incomplete_test({|Fun missing arrow|}, {|fun x |}),
    roundtrip_incomplete_test({|Unclosed parens|}, {|(1, 2|}),
    /* A sum absorbs the postfix parens, so its payload must keep their
       mask to avoid printing a closing delimiter the user never typed. */
    roundtrip_incomplete_test(
      {|Sum constructor missing its closing paren|},
      {|type T = + A(Int|},
    ),
    roundtrip_incomplete_test(
      {|Sum constructor around closed parentheses|},
      {|type T = + A((Int)|},
    ),
    roundtrip_incomplete_test({|Case missing end|}, {|case x | A => 1 |}),
    roundtrip_incomplete_test(
      {|Nested incomplete lets|},
      {|let a = 1 in let b = 2 |},
    ),
    /* Module/Sig items: masks land on Mod/Sig terms, exercised via the
       f_mod/f_sig map_term hooks */
    roundtrip_incomplete_test(
      {|Module: compound binder|},
      {|{ module x y = 1 }|},
    ),
    roundtrip_incomplete_test(
      {|Module: missing binder|},
      {|{ module  = 1 }|},
    ),
    roundtrip_incomplete_test({|Module: incomplete ModLet|}, {|{ type T }|}),
    roundtrip_incomplete_test(
      {|Module: incomplete item + brace|},
      {|{ let x = 1; let y |},
    ),
    /* #2856: an item with no `=` and a juxtaposed type pattern keeps
       every token, the trailing `w` included */
    roundtrip_incomplete_test(
      {|Module: type item missing = keeps every token|},
      {|{ type ? x Nat w }|},
    ),
    /* A signature's `type ?` is an item as it is, so what comes after is
       items of their own, here of a sort no item has. */
    roundtrip_incomplete_test(
      ~mold_sorts=false,
      {|Sig: what follows a hidden type keeps every token|},
      {|1 : { type ? ;x ;Nat ;w }|},
    ),
    /* a stranded prefix operator in the type-pattern position */
    roundtrip_incomplete_test(
      ~mold_sorts=false,
      {|Module: type item with prefix op and definition|},
      {|{ type !x = Nat }|},
    ),
    roundtrip_incomplete_test(
      ~mold_sorts=false,
      {|Sig: type item with prefix op and definition|},
      {|1 : { type !x = Nat }|},
    ),
    roundtrip_incomplete_test({|Sig: hidden type|}, {|1 : { type T }|}),
    roundtrip_incomplete_test(
      {|Sig: module, no signature after its colon|},
      {|1 : { module M : ; let x : Int }|},
    ),
    /* Typed bare rules are standalone |, => token tiles (real rule
       tiles only form inside a case), so these roundtrip via the
       unknown-op lexeme machinery, not the case wrap. Edit-derived
       orphan chains (real rule tiles) are wrapped — see the golden
       tests in Test_CanonicalCompletion. */
    roundtrip_incomplete_test({|Orphaned rule|}, {|1 | A => 2|}),
    roundtrip_incomplete_test(
      {|Orphaned rules, two clauses|},
      {|1 | A => 2 | B => 3|},
    ),
    roundtrip_incomplete_test({|Orphaned rule, no scrutinee|}, {|| A => 1|}),
    roundtrip_incomplete_test(
      {|Orphaned rule, compound scrutinee|},
      {|1 + 2 | A => 3|},
    ),
    roundtrip_incomplete_test(
      {|Orphaned rule inside parens|},
      {|(1 | A => 2) + 3|},
    ),
    /* Leading-shard loss: closing delimiters without openers; completion
       prepends the missing openers at partition start (reverse order so
       the later closer opens outermost).
       NOTE: a typed lone `end` does NOT expand into a case shard the way
       `)` expands into a paren shard — inserting it remolds rule tiles
       apart into standalone token tiles. Keyword-form leading loss
       (missing case/let) only arises from destructive edits; testing it
       needs editing actions, not Parser typing. */
    roundtrip_incomplete_test({|Unopened parens|}, {|1, 2)|}),
    roundtrip_incomplete_test({|Unopened bracket|}, {|1, 2]|}),
    roundtrip_incomplete_test({|Two unopened parens|}, {|1) + 2)|}),
    /* Middle-missing shards: targeted put-down strands the interior
       delimiter in the backpack, leaving e.g. a let tile with shards
       [0,2]; completion fills the gap in place with a hole */
    roundtrip_incomplete_test({|Let missing equals|}, {|let x in 2|}),
    roundtrip_incomplete_test({|If missing then|}, {|if true else 2|}),
    /* Keyword-form leading loss is only reachable via destructive edits:
       select and destruct the case opener, then roundtrip the resulting
       segment (case tile with shards [1]) */
    test_case(
      "Leading loss via edit: deleted case opener",
      `Quick,
      () => {
        let z = Test_Editing.mk_zipper({|§case ¦x | A => 1 end|});
        let z =
          [Action.Destruct(Local(Right, ByChar))]
          |> Test_Editing.perform(z);
        let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
        check_incomplete_roundtrip(seg);
      },
    ),
    roundtrip_incomplete_test({|Complete control|}, {|let x = 1 in x|}),
    roundtrip_incomplete_test(
      {|Complete case control|},
      {|case x | A => 1 | B => 2 end|},
    ),
  ],
);

let roundtrip_grout_string_tests = (
  "Round-Trip: Grout (String)",
  [
    /* Incomplete syntax that should produce actual grout (not Tile with "?" label) */
    /* These test whether the parser inserts grout for incomplete expressions */
    roundtrip_grout_text_test({|Incomplete: no term|}, {||}),
    roundtrip_grout_text_test({|Incomplete: convex grout|}, {|1+|}),
    roundtrip_grout_text_test(
      {|Incomplete: convex grout with secondary|},
      {|1+ |},
    ),
    roundtrip_grout_text_test({|Incomplete: two adjacent terms|}, {|1 2|}),
    roundtrip_grout_text_test(
      {|Incomplete: three adjacent terms|},
      {|1 2 3|},
    ),
    roundtrip_grout_text_test(
      {|Incomplete: terms with extra spaces|},
      {|1  2  3|},
    ),
    roundtrip_grout_text_test({|Incomplete: var then int|}, {|x 1|}),
    /* NOTE: top-level orphaned rules (`1 | A => 2`) do not roundtrip
       through the PLAIN parse path (MakeTerm's generic hole path drops
       the tile tokens at Exp sort) — but they DO roundtrip through the
       canonical-completion path, which wraps them in a synthesized
       case/end; see "Orphaned rule" in roundtrip_incomplete_tests. */
  ],
);

/* ============================================================================
   Term-to-Term Round-Trip Tests
   ============================================================================
   These tests verify the full round-trip: term → segment → term
   Unlike string-based tests, these compare terms directly using Exp.equal,
   which ignores IDs and parentheses. This tests structural preservation.
   ============================================================================ */

/* NOTE: Term-to-term round-trip tests (term → segment → term with strict == equality)
   were removed due to ID list length mismatch between FreshGrammar and MakeTerm.
   See plans/secondary-in-terms-v2.md "ID List Length Mismatch" section for details.

   FreshGrammar creates terms with 1 ID regardless of structure, but MakeTerm
   collects IDs from all skeleton pieces (e.g., N-1 IDs for N-element MultiHole).
   This causes strict equality to fail even though the term content is identical.

   String-based tests (grout_term_to_seg_to_string_tests, roundtrip_grout_string_tests)
   still provide coverage for grout round-tripping. */

/* ============================================================================
   PROJECTOR ROUND-TRIP TESTS

   These tests verify that projectors round-trip correctly through:
   text → segment → term → segment → text

   Projector syntax: ^^<kind>(<content>)
   Where <kind> is one of: fold, slider, sliderf, check, text, card, livelit, csv
   (probe and statics are refractors with different behavior)
   ============================================================================ */

let roundtrip_projector_tests = (
  "Round-Trip: Projectors",
  [
    /* Simple projector wrapping a literal */
    roundtrip_test({|Slider: integer|}, {|^^slider(50)|}),
    roundtrip_test({|SliderF: float|}, {|^^sliderf(0.500000)|}),
    roundtrip_test({|Checkbox: true|}, {|^^check(true)|}),
    roundtrip_test({|Checkbox: false|}, {|^^check(false)|}),
    /* Projector in expression context */
    roundtrip_test({|Slider in let|}, {|let x = ^^slider(50) in x + 1|}),
    /* Test secondary inside various wrappers */
    roundtrip_test({|Parens: simple|}, {|(1 + 2)|}),
    roundtrip_test({|Fold: simple|}, {|^^fold(1 + 2)|}),
    roundtrip_test({|Fold in function|}, {|fun x -> ^^fold(x * 2)|}),
    /* Nested projectors */
    roundtrip_test({|Nested: slider in fold|}, {|^^fold(^^slider(50) + 1)|}),
    /* Projector with spacing inside content - leading/trailing spaces in parens */
    roundtrip_test({|Parens: inner spaced|}, {|( 50 )|}),
    roundtrip_test({|Slider: inner spaced|}, {|^^slider( 50 )|}),
    roundtrip_test({|Fold: inner spaced|}, {|^^fold( 1 + 2 )|}),
    roundtrip_test({|Fold in pattern|}, {|fun ^^fold(x, y) -> x+y|}),
    roundtrip_test({|Fold in type|}, {|type T = ^^fold((Int, String)) in 1|}),
    test_case("A table is made a table once", `Quick, () =>
      List.iter(
        [
          ("^^table([(a=1), (a=2)])", "^^table([(a=1), (a=2)])"),
          (
            "^^table([(a=[(b=1)]), (a=[(b=2)])])",
            "^^table([(a=^^table([(b=1)])), (a=^^table([(b=2)]))])",
          ),
        ],
        ~f=((src, expected)) =>
        check(
          string,
          src,
          expected,
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings={
              ...ExpToSegment.Settings.editable(~inline=true),
              project_tables: true,
            },
            Option.value_exn(Parser.to_term(src, ~root=Exp)),
          )
          |> Printer.of_segment(~holes="?", ~refractors=[]),
        )
      )
    ),
  ],
);

/* printed_term has every parenthesis that its text has, so that it, or a part
   of it, can be printed in turn. */
let printed_term_prints_alike = {
  let settings = ExpToSegment.Settings.editable(~inline=true);
  let text = exp =>
    ExpToSegment.exp_to_segment(
      ~settings,
      ~ctx=Language.Builtins.ctx_init(Some(Int)),
      exp,
    )
    |> Printer.of_segment(~holes="?");
  QuickAndSlow.law(
    ~quick=50,
    ~count=500,
    "printing printed_term gives the same text",
    QCheck.pair(QCheck_Util.arb_exp_full(), QCheck.int),
    ((exp, seed)) => {
      let exp = QCheck_Util.with_multiholes(exp, seed);
      let once = text(exp);
      let again =
        text(
          ExpToSegment.printed_term(
            ~settings,
            ~ctx=Language.Builtins.ctx_init(Some(Int)),
            exp,
          ),
        );
      String.equal(once, again)
      || QCheck.Test.fail_reportf("once: %s\nagain: %s", once, again);
    },
  );
};

/* Reading a segment and printing the term exactly gives the segment again. */
let exact_print_is_identity = (seg: Segment.t): bool => {
  let term = MakeTerm.go(seg).term;
  let seg2 = exp_to_segment_roundtrip(term);
  let holds = (what: string, held: bool) =>
    held
    || QCheck.Test.fail_reportf(
         "%s differ.\nRead: %s\nPrinted back: %s",
         what,
         print_seg(seg),
         print_seg(seg2),
       );
  holds("The texts", String.equal(print_seg(seg), print_seg(seg2)))
  && holds(
       "The tile ids",
       List.equal(String.equal, tile_ids(seg), tile_ids(seg2)),
     )
  && holds("The segments", Segment.equiv_mod_grout(seg, seg2))
  /* P3 closure: reparsing the print gives the same term */
  && holds(
       "The terms read from the two",
       Language.Exp.fast_equal_with_annotations(
         term,
         MakeTerm.go(seg2).term,
       ),
     );
};

/* Start from the parser's segment so the print has the original tile ids. */
let arb_segment_fixpoint =
  QuickAndSlow.law(
    ~quick=10,
    ~count=50,
    ~slow_cases=QCheck_Util.arb_exp_full(),
    "ExpToSegment: PreserveExact segment fixpoint on generated exps",
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
    exp => {
      let text =
        exp
        |> ExpToSegment.exp_to_segment(
             ~ctx=ExpToSegment.in_scope_everywhere,
             ~settings=ExpToSegment.Settings.editable(~inline=true),
             _,
           )
        |> Printer.of_segment(~holes="?", ~refractors=[], _);
      switch (Parser.to_segment(text, ~root=Exp)) {
      /* The reader turns an exception into None. */
      | None =>
        QCheck.Test.fail_reportf("Printed text doesn't read: %s", text)
      | Some(seg) => exact_print_is_identity(seg)
      };
    },
  );

let arb_perturbed_fixpoint = {
  let choices = QCheck.(array_size(Gen.int_bound(24), int_bound(5)));
  QuickAndSlow.law(
    ~quick=10,
    ~count=50,
    ~slow_cases=QCheck.pair(QCheck_Util.arb_exp_full(), choices),
    "ExpToSegment: secondary-perturbed segment fixpoint on generated exps",
    QCheck.pair(QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()), choices),
    ((exp, choices)) => {
      let text = QCheck_Util.fuzz_whitespace(choices, defensive_print(exp));
      switch (Parser.to_segment(text, ~root=Exp)) {
      | None =>
        QCheck.Test.fail_reportf("Printed text doesn't read: %s", text)
      | Some(seg) => exact_print_is_identity(seg)
      };
    },
  );
};

let defensive_paren_tests = (
  "ExpToSegment: Defensive parenthesization",
  [
    /* A module item printed on its own (an error message's term) gets the
       same parens as inside its module. */
    test_case(
      {|A bare module item keeps its expression's parens|},
      `Quick,
      () => {
        module F = IdTagged.FreshGrammar;
        let item =
          F.Mod.mod_let(
            F.Pat.var("x"),
            F.Exp.bin_op(
              Int(Times),
              F.Exp.bin_op(Int(Plus), F.Exp.int(1), F.Exp.int(2)),
              F.Exp.int(3),
            ),
          );
        let printed =
          ExpToSegment.any_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            Mod(item),
          )
          |> Printer.of_segment(~holes="?");
        check(string, {|Printed|}, {|let x = (1 + 2) * 3|}, printed);
        switch (Parser.to_term("{ " ++ printed ++ " }", ~root=Exp)) {
        | Some(parsed) =>
          check(
            bool,
            {|Parses back to the item|},
            true,
            Exp.fast_equal(parsed, F.Exp.module_([item])),
          )
        | None => Alcotest.fail("Failed to parse " ++ printed)
        };
      },
    ),
    /* A field that is itself a one-field tuple keeps its own parens:
       `((a=Int), Int)` and `(a=Int, Int)` are different types. */
    test_case(
      {|Nested one-field tuples keep their parens|},
      `Quick,
      () => {
        let print = (any: Any.t) =>
          ExpToSegment.any_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            any,
          )
          |> Printer.of_segment(~holes="?");
        module F = IdTagged.FreshGrammar;
        check(
          string,
          {|Expression|},
          {|((_=1), 2)|},
          print(
            Exp(F.Exp.tuple([F.Exp.tuple([F.Exp.int(1)]), F.Exp.int(2)])),
          ),
        );
        check(
          string,
          {|Singleton expression|},
          {|(_=(1, 2))|},
          print(
            Exp(F.Exp.tuple([F.Exp.tuple([F.Exp.int(1), F.Exp.int(2)])])),
          ),
        );
        check(
          string,
          {|Type|},
          {|((a=Int), Int)|},
          print(
            Typ(
              F.Typ.prod([
                F.Typ.prod_entries([F.Typ.labeled("a", F.Typ.int())]),
                F.Typ.int(),
              ]),
            ),
          ),
        );
        check(
          string,
          {|Pattern|},
          {|((_=x), y)|},
          print(
            Pat(
              F.Pat.tuple([
                F.Pat.tuple_entries([
                  F.Pat.labeled'(
                    F.Label.explicit_non_label(),
                    F.Pat.var("x"),
                  ),
                ]),
                F.Pat.var("y"),
              ]),
            ),
          ),
        );
      },
    ),
    test_case(
      "Operators after a closing angle",
      `Quick,
      () => {
        module F = IdTagged.FreshGrammar;
        let m = F.Exp.typ_ap(F.Exp.var("m"), F.Typ.int());
        let x = F.Exp.var("x");
        List.iter(
          [
            (F.Exp.dot(m, F.Label.label("push")), "m @< Int > .push"),
            (F.Exp.tuple_extension(m, x), "(m @< Int >) ... x"),
            (Exp.fresh(BinOp(Poly(Equals), m, x)), "m @< Int > == x"),
            (Exp.fresh(BinOp(Float(Equals), m, x)), "m @< Int > ==. x"),
          ],
          ~f=((e, expected)) => {
            check(string, "printed", expected, defensive_print(e));
            Test_Menhir.check_printed_term(e);
          },
        );
        let left = Exp.fresh(BinOp(Int(Plus), x, m));
        let e = Exp.fresh(BinOp(Poly(Equals), left, x));
        check(
          string,
          "rightmost operand",
          "x + m @< Int > == x",
          defensive_print(e),
        );
        Test_Menhir.check_printed_term(e);
      },
    ),
    /* A stranded prefix operator keeps its operand as a one-piece
       multihole; with the operator it isn't atomic, so `.a` after it
       doesn't move under the operator. */
    test_case(
      "A stranded prefix operator before a dot",
      `Quick,
      () => {
        let one = Exp.fresh(Parens(Exp.fresh(Var("x"))));
        let stranded = {
          let hole = Exp.fresh(MultiHole([Exp(one)]));
          {
            ...hole,
            annotation: {
              ...hole.annotation,
              lexeme: Some("-"),
            },
          };
        };
        check(
          string,
          "printed",
          "(-(x)).a",
          defensive_print(
            Exp.fresh(
              Dot(stranded, IdTagged.FreshGrammar.Label.label("a")),
            ),
          ),
        );
      },
    ),
    test_case(
      "A function in parens shows its argument type",
      `Quick,
      () => {
        let f =
          Exp.fresh(
            Fun(
              Pat.fresh(Wild),
              Exp.fresh(Atom(String("s"))),
              Some(Typ.fresh(Unknown(SynSwitch))),
              None,
            ),
          );
        check(
          string,
          "printed",
          {|(fun _:? -> "s")|},
          defensive_print(Exp.fresh(Parens(f))),
        );
      },
    ),
  ],
);

let value_of = (term: Exp.t): Exp.t => {
  let (elab, eval_info) = StandaloneProgram.prepare(term);
  fst(Evaluator.evaluate(~env=Builtins.env_init, ~eval_info, elab));
};

let as_result = (~core=CoreSettings.on, term: Exp.t): string =>
  term
  |> ExpToSegment.exp_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings=ExpToSegment.Settings.of_core(~inline=false, core),
     )
  |> PrettySegment.prettify
  |> print_seg;

let result_text = (~show_ascriptions, ~show_fixpoints, src) =>
  AtOnce.written_exp(src)
  |> value_of
  |> as_result(
       ~core={
         ...CoreSettings.on,
         evaluation: {
           ...CoreSettings.Evaluation.init,
           show_ascriptions,
           show_fixpoints,
           show_fn_bodies: true,
         },
       },
     );

let evaluated_binding_tests = (
  "ExpToSegment: Evaluated bindings",
  [
    test_case(
      "Evaluating a test in a binder keeps one pair of parentheses",
      `Quick,
      () => {
        let src = "typfun (test x end) -> x";
        check(
          string,
          "binder",
          src,
          result_text(~show_ascriptions=false, ~show_fixpoints=false, src),
        );
      },
    ),
    test_case(
      "The result hides an elaborated fixpoint with its casts shown",
      `Quick,
      () => {
        let show = show_fixpoints =>
          result_text(
            ~show_ascriptions=true,
            ~show_fixpoints,
            "1 === (let f = fun x -> f(x) in f(1))",
          )
          |> String.is_substring(~substring="fix ");
        check(bool, "shown", true, show(true));
        check(bool, "hidden", false, show(false));
      },
    ),
    test_case(
      "A written type on a different fix binder stays visible",
      `Quick,
      () => {
        let text =
          result_text(
            ~show_ascriptions=true,
            ~show_fixpoints=false,
            "1 === (let f = fix f:Int -> 0 in f)",
          );
        check(
          bool,
          text,
          true,
          String.is_substring(text, ~substring="fix "),
        );
      },
    ),
  ],
);

/* A recursive `let` elaborates to a fixpoint, which printing hides when
   asked, whether or not ascriptions show. */
let hidden_fixpoint_tests = (
  "ExpToSegment: Hidden fixpoints",
  List.map(
    [true, false],
    ~f=show_ascriptions => {
      let name =
        "Recursive let hides its fixpoint, ascriptions "
        ++ (show_ascriptions ? "shown" : "hidden");
      test_case(
        name,
        `Quick,
        () => {
          let src = "let f = fun x -> f(x) in f";
          let (_, elab) =
            Statics.mk(
              CoreSettings.on,
              Builtins.ctx_init(Some(Int)),
              Option.value_exn(Parser.to_term(src, ~root=Exp)),
            );
          switch (elab.term) {
          | Let(_, { term: FixF(_), _ }, _) => ()
          | _ => fail("expected a recursive let with a fixpoint")
          };
          let settings = {
            ...exp_to_segment_settings,
            show_ascriptions,
            hide_fixpoints: true,
          };
          let printed =
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings,
              elab,
            )
            |> print_seg;
          let expected =
            show_ascriptions ? "let f = fun x:? -> f(x) in f" : src;
          check(string, "whole recursive definition", expected, printed);
        },
      );
    },
  ),
);

/* A closing `>` and a following `=` or `.` are one token to the reader, so
   the printer keeps a space between them. Every left operand that can end in a type application, before everything that
   can follow it. */
module AfterAngle = {
  module F = IdTagged.FreshGrammar;
  let x = () => F.Exp.var("x");
  let m = () => F.Exp.typ_ap(F.Exp.var("m"), F.Typ.int());
  let hole = parts =>
    F.Exp.multi_hole(List.map(parts, ~f=e => Grammar.Exp(e)));
  let bin = (op, l, r) => Exp.fresh(BinOp(op, l, r));

  let lefts: list(unit => Exp.t) = [
    m,
    () => bin(Int(Plus), x(), m()),
    () => bin(Bool(And), x(), m()),
    () => hole([x(), m()]),
    () => Exp.fresh(Ap(Reverse, m(), x())),
    () => Exp.fresh(Fun(Pat.fresh(Wild), m(), None, None)),
    () => Exp.fresh(If(x(), x(), m())),
    () => Exp.fresh(Let(Pat.fresh(Var("y")), x(), m())),
    () => F.Exp.cons(~ty=F.Typ.unknown(Internal), x(), m()),
    () => F.Exp.list_concat(~ty=F.Typ.unknown(Internal), x(), m()),
    () => F.Exp.tuple_extension(x(), m()),
    () => Exp.fresh(Seq(x(), m())),
    () => F.Exp.tuple([x(), m()]),
    () => Exp.fresh(UnOp(Int(Minus), m())),
    /* `-.` is not here: it prints as `-0.0 -. m`, another form. */
    () => Exp.fresh(UnOp(Bool(Not), m())),
  ];

  /* Those that may begin with `=` or `.`, and two that may not. */
  let quick_followers: list(Exp.t => Exp.t) = [
    l => bin(Poly(Equals), l, x()),
    l => bin(Float(Equals), l, x()),
    l => bin(Int(Plus), l, x()),
    l => F.Exp.dot(l, F.Label.label("a")),
    l => F.Exp.tuple_extension(l, x()),
    l => hole([l, x()]),
    /* `l` where a label stands, before the label's `=` */
    l =>
      F.Exp.tuple_entries([
        F.Exp.labeled'(F.Label.multi_hole([Exp(l)]), x()),
      ]),
  ];

  let all_followers =
    quick_followers
    @ [
      l => F.Exp.cons(~ty=F.Typ.unknown(Internal), l, x()),
      l => F.Exp.list_concat(~ty=F.Typ.unknown(Internal), l, x()),
      l => Exp.fresh(Seq(l, x())),
      l => F.Exp.tuple([l, x()]),
      l => Exp.fresh(Ap(Forward, l, x())),
      l => F.Exp.typ_ap(l, F.Typ.int()),
      l => F.Exp.asc(l, F.Typ.int()),
    ]
    @ List.map(Operators.all_of_op_bin, ~f=(op, l) => bin(op, l, x()));

  let reads_as = (program: Exp.t, text: string): bool =>
    switch (Typed.read(text)) {
    | Some(term) => Printed.equal.exp(program, term)
    | None => false
    };

  /* [text] without one pair of parentheses that closes right after a
     closing angle, for each such pair. */
  let each_pair_dropped = (text: string): list(string) => {
    let rec opening = (i, depth) =>
      switch (text.[i]) {
      | '(' when depth == 0 => i
      | '(' => opening(i - 1, depth - 1)
      | ')' => opening(i - 1, depth + 1)
      | _ => opening(i - 1, depth)
      };
    String.to_list(text)
    |> List.filter_mapi(~f=(j, c) =>
         Char.equal(c, ')') && j > 0 && Char.equal(text.[j - 1], '>')
           ? {
             let i = opening(j - 1, 0);
             Some(
               String.prefix(text, i)
               ++ String.sub(text, ~pos=i + 1, ~len=j - i - 1)
               ++ String.drop_prefix(text, j + 1),
             );
           }
           : None
       );
  };

  let print_reads_back = (e: Exp.t): option(string) => {
    let text = defensive_print(e);
    reads_as(e, text) ? None : Some(text);
  };

  /* Known failing: an operand of `...` needs no parentheses here. Dev prints
     them too: the printer parenthesizes the operands of `...` as a dot's,
     though the reader takes `...` as loosely as `+`. */
  let known_needless = ["x ... (m @< Int >)", "(m @< Int >) ... x"];

  /* The one pair of each print with such an operand is excused. */
  let excused = (text: string): int =>
    List.count(["... (m @< Int >)", "m @< Int >) ... "], ~f=substring =>
      String.is_substring(text, ~substring)
    );

  /* No parentheses that close right after a closing angle can be left out. */
  let parens_are_needed = (e: Exp.t): option(string) => {
    let text = defensive_print(e);
    let needless =
      each_pair_dropped(text)
      |> List.count(~f=dropped => reads_as(e, dropped));
    needless > excused(text) ? Some(text) : None;
  };

  /* Once this fails, the known failing examples and their excuse go. */
  let known_test =
    test_case("known failing: an operand of ... in parentheses", `Quick, () =>
      List.iter2_exn(
        known_needless,
        [
          (F.Exp.tuple_extension(x(), m()), "x ... m @< Int >"),
          (F.Exp.tuple_extension(m(), x()), "m @< Int > ... x"),
        ],
        ~f=(known, (e, without)) => {
          check(string, "printed", known, defensive_print(e));
          check(
            bool,
            "reads the same without them",
            true,
            reads_as(e, without),
          );
        },
      )
    );

  let law = (name, speed, followers, property: Exp.t => option(string)) =>
    test_case(name, speed, () =>
      check(
        list(string),
        name,
        [],
        List.concat_map(followers, ~f=follow =>
          List.filter_map(lefts, ~f=left => property(follow(left())))
        ),
      )
    );

  let tests = [
    known_test,
    ...List.concat_map(
         [
           ("what follows a closing angle reads back", print_reads_back),
           (
             "parentheses after a closing angle are needed",
             parens_are_needed,
           ),
         ],
         ~f=((name, property)) =>
         [
           law(name, `Quick, quick_followers, property),
           law(name ++ ", every operator", `Slow, all_followers, property),
         ]
       ),
  ];
};

/* Typing a module path and printing it exactly preserves the text, tile
   identities and molds, including the expression tiles inside type arguments. */
let typed_path_roundtrips = text => {
  let seg =
    Settle.type_text(
      ~auto_indent=false,
      Token.to_list(text),
      Zipper.init(),
      ~root=Exp,
    )
    |> Option.value_exn
    |> Zipper.unselect_and_zip(~erase_buffer=true);
  (
    String.equal(text, print_seg(seg))
    || QCheck.Test.fail_reportf(
         "typed_path_roundtrips: %s became %s",
         text,
         print_seg(seg),
       )
  )
  && exact_print_is_identity(seg);
};

let property_tests = (
  "Round-Trip: Property",
  printed_term_prints_alike
  @ arb_segment_fixpoint
  @ arb_perturbed_fixpoint
  @ AfterAngle.tests
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "typed_path_roundtrips",
      QCheck_Util.core_typs(QCheck.make(MenhirParser.AST.gen_module_path)),
      path =>
      typed_path_roundtrips("x:" ++ QCheck_Util.show_core_typ(path))
    )
  @ [
    test_case("Other contexts and literal spellings", `Quick, () =>
      List.iter(
        [
          {|():x("abc")|},
          "fun x:T(true) -> x",
          "let x:T(1e3) = y in x",
          "x : T -> U( 007 )",
          "x:T(f(0))",
          "(x:T)(0)",
          "x:T(a)",
        ],
        ~f=text =>
        check(bool, text, true, typed_path_roundtrips(text))
      )
    ),
  ],
);

/* pad_ids: padding/replacement ids must be derived, not minted —
   printing is a pure function of the term */
/* Constructor arguments can get casts with the same placeholder ids for
   a hole and for a type beside it. Their spelling must not depend on ids. */
let shared_type_ids =
  QuickAndSlow.law(
    ~quick=6,
    ~count=100,
    "a shared id does not turn a type beside a hole into a hole",
    QCheck_Util.arb_shared_typ(~steps=6),
    steps => {
      let hole = Typ.fresh(Unknown(Hole(EmptyHole)));
      let t =
        Typ.fresh(
          Prod([
            Unlabeled(Typ.fresh(List(hole))),
            Unlabeled(QCheck_Util.shared_typ(steps)),
          ]),
        );
      let shared =
        Grammar.map_typ_annotation(
          (a: IdTagged.IdTag.t) =>
            {
              ...a,
              ids: [Id.invalid],
            },
          t,
        );
      let show = t =>
        QCheck_Util.show_core_exp(Exp.fresh(Asc(Exp.fresh(Var("x")), t)));
      String.equal(show(t), show(shared))
      || QCheck.Test.fail_reportf(
           "distinct %s, shared %s",
           show(t),
           show(shared),
         );
    },
  );

let pad_ids_tests = (
  "ExpToSegment.PadIds",
  shared_type_ids
  @ [
    Alcotest.test_case(
      "padding is deterministic",
      `Quick,
      () => {
        let base = Id.mk();
        Alcotest.(check(bool))(
          "two pads agree",
          true,
          List.equal(
            Id.equal,
            PadIds.pad_ids(3, [base]),
            PadIds.pad_ids(3, [base]),
          ),
        );
      },
    ),
    Alcotest.test_case(
      "duplicate replacement is deterministic and distinct",
      `Quick,
      () => {
        let base = Id.mk();
        let a = PadIds.pad_ids(2, [base, base]);
        let b = PadIds.pad_ids(2, [base, base]);
        Alcotest.(check(bool))("stable", true, List.equal(Id.equal, a, b));
        Alcotest.(check(bool))(
          "no dups",
          true,
          List.length(List.dedup_and_sort(~compare=Id.compare, a)) == 2,
        );
      },
    ),
    Alcotest.test_case(
      "derived stream avoids Id.next chains",
      `Quick,
      () => {
        let base = Id.mk();
        let padded = PadIds.pad_ids(4, [base]) |> List.tl_exn;
        let nexts = [
          Id.next(base),
          Id.next(Id.next(base)),
          Id.next(Id.next(Id.next(base))),
        ];
        Alcotest.(check(bool))(
          "disjoint from next chain",
          true,
          List.for_all(
            ~f=id => !List.mem(nexts, id, ~equal=Id.equal),
            padded,
          ),
        );
      },
    ),
    /* Terms carrying a single id (as evaluation produces) have an empty ids
       tail, so call sites must pass ~base explicitly: falling back to
       Id.invalid made every case's k-th rule tile derive the same id. */
    Alcotest.test_case(
      "rule tile ids differ across single-id cases",
      `Quick,
      () => {
        let int_lit = n => Exp.fresh(Atom(Int(Util.Bigint.of_int(n))));
        let case = (a, b) =>
          Exp.fresh(
            Match(
              int_lit(0),
              [
                (Pat.fresh(Wild), int_lit(a)),
                (Pat.fresh(Wild), int_lit(b)),
              ],
            ),
          );
        let ids =
          Exp.fresh(
            Tuple([Unlabeled(case(1, 2)), Unlabeled(case(3, 4))]),
          )
          |> exp_to_segment
          |> tile_ids;
        Alcotest.(check(int))(
          "no duplicate tile ids",
          List.length(ids),
          List.length(List.dedup_and_sort(~compare=String.compare, ids)),
        );
      },
    ),
    /* A parsed declaration carries one id, so its commas take theirs from it.
       Print the two apart, as two pastes do: in one print
       uniquify_repeated_pieces would give a repeated id anew. */
    Alcotest.test_case(
      "comma ids differ between type declarations printed apart",
      `Quick,
      () => {
        let ids = name =>
          Exp.fresh(
            TyAlias(
              TPat.fresh(
                Param(
                  TPat.fresh(Var(TyVar.of_written(name))),
                  [
                    TPat.fresh(Var(TyVar.of_written("x"))),
                    TPat.fresh(Var(TyVar.of_written("y"))),
                  ],
                ),
              ),
              Typ.fresh(Atom(Int)),
              Exp.fresh(Atom(Int(Util.Bigint.of_int(0)))),
            ),
          )
          |> exp_to_segment
          |> tile_ids;
        let ids = ids("A") @ ids("B");
        Alcotest.(check(int))(
          "no duplicate tile ids",
          List.length(ids),
          List.length(List.dedup_and_sort(~compare=String.compare, ids)),
        );
      },
    ),
    Alcotest.test_case(
      "ids of derivation terms are theirs alone, and the same at each print",
      `Quick,
      () => {
        let rec ids = seg =>
          List.concat_map(
            seg,
            ~f=
              fun
              | Piece.Tile(t) => [
                  t.id,
                  ...List.concat_map(t.children, ~f=ids),
                ]
              | Grout({ id, _ })
              | Projector({ id, _ }) => [id]
              | Secondary(_) => [],
          );
        /* Each form that prints as several tiles, on its own */
        List.iter(
          [
            "x.fst",
            "x.snd",
            "L(x)",
            "R(x)",
            "roll(x)",
            "unroll(x)",
            "fun a -> (x, y)",
            "fun a -> [x, y, z]",
            "let (a, b) = x in a",
            "case x | L(a) => a | R(b) => b end",
            /* holes with several parts, of each sort */
            "x y z",
            "fun a b c -> a",
            "fun a : T U V -> a",
            "fun a : rec s t -> T -> a",
          ],
          ~f=text => {
            let parse = () =>
              Option.value_exn(Parser.to_term(text, ~root=Drv(Exp)));
            let printed = term => ids(exp_to_segment(term));
            let term = parse();
            Alcotest.(check(bool))(
              text ++ ", parsed twice",
              false,
              List.contains_dup(
                printed(term) @ printed(parse()),
                ~compare=Id.compare,
              ),
            );
            /* The printer gives a repeated id's second tile a new one. */
            Alcotest.(check(list(string)))(
              text ++ ", printed twice",
              List.map(printed(term), ~f=Id.to_string),
              List.map(printed(term), ~f=Id.to_string),
            );
          },
        );
      },
    ),
  ],
);

/* `:` is an operator character: printed flush against a following operator
   character the two lex as one token (`:+` is no form), so should_add_space
   keeps them apart. */
let spacing_tests = (
  "Ascription spacing",
  [
    test_case("`:` stays apart from a following operator character", `Quick, () => {
      check(bool, ": then +", true, ExpToSegment.should_add_space(":", "+"))
    }),
  ],
);

let idempotence_tests = (
  "Print idempotence",
  [
    test_case(
      "printing a parenthesized bare sum is idempotent",
      `Quick,
      () => {
        let src = {|type T = + Adid in ?|};
        switch (Parser.to_term(src, ~root=Exp)) {
        | None => fail("failed to parse " ++ src)
        | Some(exp) =>
          let once = print_seg(exp_to_segment(exp));
          switch (Parser.to_term(once, ~root=Exp)) {
          | None => fail("failed to reparse " ++ once)
          | Some(exp') =>
            check(
              string,
              "second print equals the first",
              once,
              print_seg(exp_to_segment(exp')),
            )
          };
        };
      },
    ),
  ],
);

/* A type binder that statics named, by its site or as a renaming, prints as
   the user wrote it, so results and the stepper show the program's own
   names. */
/* [text], parsed, with each type variable written as a key of
   [renamings] renamed to its value. */
let parse_renaming = (renamings, text) => {
  let rename = x =>
    List.Assoc.find(renamings, TyVar.written(x), ~equal=String.equal)
    |> Option.value(~default=x);
  switch (Parser.to_term(text, ~root=Exp)) {
  | Some(exp) =>
    Exp.map_term(
      ~f_typ=
        (continue, ty) =>
          continue(
            switch (Typ.var_of(ty)) {
            | Some(x) =>
              Language.Typ.with_term(ty, Var(rename(x)): Typ.term)
            | None => ty
            },
          ),
      ~f_tpat=
        (continue, tp) =>
          continue(
            Option.value_map(TPat.tyvar_of_utpat(tp), ~default=tp, ~f=x =>
              TPat.rename(rename(x), tp)
            ),
          ),
      exp,
    )
  | None => fail("parse failure: " ++ text)
  };
};

let prints_as = (expected, exp) =>
  check(
    string,
    expected,
    print_seg(exp_to_segment(parse_renaming([], expected))),
    print_seg(exp_to_segment(exp)),
  );

/* A result shows a function as a fold that has the function's id. The hidden
   function is parsed, too, but is not on the page: the marks and the arms of a
   term look for the piece that is. */
let folded_function_tests = (
  "ExpToSegment.FoldedFunction",
  [
    test_case("a folded function's id leads to the fold", `Quick, () =>
      List.iter(
        ["fun x -> x", "typfun a -> 1"],
        ~f=code => {
          let exp = Option.value_exn(Parser.to_term(code, ~root=Exp));
          let folded =
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings={
                ...exp_to_segment_settings,
                fold_fn_bodies: `Fold,
              },
              exp,
            );
          let term_data = MakeTerm.go_impl(folded).term_data;
          check(int, code ++ " is one piece", 1, List.length(folded));
          List.iter(folded, ~f=fold =>
            check(
              option(segment),
              code,
              Some([fold]),
              TermData.root_piece(Piece.id(fold), term_data)
              |> Option.map(~f=piece => [piece]),
            )
          );
        },
      )
    ),
  ],
);

let renamed_binder_tests = (
  "ExpToSegment.RenamedBinder",
  [
    test_case(
      "renamed binders print as written where nothing in scope prints so",
      `Quick,
      () =>
      prints_as(
        "typfun T -> (? : T -> poly T -> T)",
        parse_renaming(
          [
            ("Ta", TyVar_Util.renamed("T", 1)),
            ("Tb", TyVar_Util.renamed("T", 2)),
          ],
          "typfun Ta -> (? : Ta -> poly Tb -> Tb)",
        ),
      )
    ),
    test_case(
      "a renamed binder whose scope uses its written name prints apart",
      `Quick,
      () =>
      prints_as(
        "typfun T1 -> ((? : T), (? : T1))",
        parse_renaming(
          [("Ta", TyVar_Util.renamed("T", 1))],
          "typfun Ta -> ((? : T), (? : Ta))",
        ),
      )
    ),
    /* The printer does not know what is in scope where the term is read,
       so a number could make the name one bound there. */
    test_case(
      "a renaming bound outside the term prints as written", `Quick, () =>
      prints_as(
        "((? : T), (? : T))",
        parse_renaming(
          [("Ta", TyVar_Util.renamed("T", 1))],
          "((? : T), (? : Ta))",
        ),
      )
    ),
    test_case(
      "a renamed binder whose scope uses another renaming of its name prints apart",
      `Quick,
      () =>
      prints_as(
        "typfun T2 -> ((? : T), (? : T2))",
        parse_renaming(
          [
            ("Ta", TyVar_Util.renamed("T", 1)),
            ("Tb", TyVar_Util.renamed("T", 2)),
          ],
          "typfun Tb -> ((? : Ta), (? : Tb))",
        ),
      )
    ),
    /* A binder written where its name was free can end up, by substitution,
       around a renaming of that name. Its whole scope is in the term, so
       it is the one printed apart, with the lowest number free. */
    test_case(
      "a written binder under a renaming of its name that its scope uses prints apart",
      `Quick,
      () =>
      prints_as(
        "typfun T -> typfun T1 -> (? : T)",
        parse_renaming(
          [("Ta", TyVar_Util.renamed("T", 1))],
          "typfun Ta -> typfun T -> (? : Ta)",
        ),
      )
    ),
    test_case(
      "a written binder whose scope uses a renaming bound outside the term prints apart",
      `Quick,
      () =>
      prints_as(
        "typfun T1 -> (? : T)",
        parse_renaming(
          [("Ta", TyVar_Util.renamed("T", 1))],
          "typfun T -> (? : Ta)",
        ),
      )
    ),
    /* A sum's constructor is not a type variable: it neither makes a binder
       of its name print apart nor prints as one. */
    test_case(
      "a renamed binder whose scope holds a constructor of its name prints as written",
      `Quick,
      () =>
      prints_as(
        "typfun T -> fun (x : T(Int) + C(T)) -> x",
        parse_renaming(
          [("Ta", TyVar_Util.renamed("T", 1))],
          "typfun Ta -> fun (x : T(Int) + C(Ta)) -> x",
        ),
      )
    ),
    test_case(
      "a constructor named as a binder printed apart keeps its name",
      `Quick,
      () =>
      prints_as(
        "typfun T1 -> fun (x : T -> (T(Int) + C(T1))) -> x",
        parse_renaming(
          [("Ta", TyVar_Util.renamed("T", 1))],
          "typfun T -> fun (x : Ta -> (T(Int) + C(T))) -> x",
        ),
      )
    ),
    /* Statics names each binder by its id, which says nothing of where in the
       text it is. */
    test_case(
      "binders of one name are numbered in the order of the text, whatever their ids",
      `Quick,
      () => {
        let (first, second) = {
          let (x, y) = (Language.Id.mk(), Language.Id.mk());
          Language.Id.compare(x, y) < 0 ? (x, y) : (y, x);
        };
        List.iter(
          ~f=
            ((middle, inner)) =>
              prints_as(
                "typfun T -> typfun T1 -> typfun T2 -> ((? : T), (? : T1), (? : T2))",
                parse_renaming(
                  [
                    ("Ta", TyVar.of_written("T")),
                    ("Tb", TyVar.at("T", Binder(middle))),
                    ("Tc", TyVar.at("T", Binder(inner))),
                  ],
                  "typfun Ta -> typfun Tb -> typfun Tc -> ((? : Ta), (? : Tb), (? : Tc))",
                ),
              ),
          [(first, second), (second, first)],
        );
      },
    ),
    test_case("a renaming apart takes no name the term writes", `Quick, () =>
      prints_as(
        "typfun T2 -> ((? : T), (? : T1), (? : T2))",
        parse_renaming(
          [("Ta", TyVar_Util.renamed("T", 1))],
          "typfun Ta -> ((? : T), (? : T1), (? : Ta))",
        ),
      )
    ),
    test_case(
      "a site-named typfun around a theorem keeps its name and round-trips",
      `Quick,
      () => {
        let roundtrip_well_typed = src => {
          let exp = parse_renaming([], src);
          let (_, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
          let printed = print_seg(exp_to_segment(elab));
          let reparsed = parse_renaming([], printed);
          let (info_map, _) =
            Statics.mk(
              CoreSettings.on,
              Builtins.ctx_init(Some(Int)),
              reparsed,
            );
          check(list(string), printed, [], ErrorPrint.all(info_map));
        };
        roundtrip_well_typed(
          "typfun a -> theorem t = (fun (x : a) -> true)(?) in ()",
        );
        roundtrip_well_typed(
          "typfun a -> fun (x : a) -> typfun a -> theorem t = (fun (y : a) -> true)(?) in x",
        );
      },
    ),
    test_case(
      "a renamed type binder prints as written",
      `Quick,
      () => {
        let written =
          switch (Parser.to_term("typfun y -> (? : y)", ~root=Exp)) {
          | Some(e) => e
          | None => fail("parse failure")
          };
        let renamed =
          switch (Exp.unwrap(written)) {
          | (TypFun(tp, body, name), rewrap) =>
            TypFun(
              TPat.rename(TyVar_Util.renamed("y", 1), tp),
              Exp.map_term(
                ~f_typ=
                  (_, ty) =>
                    Typ.resolve_vars(
                      Ctx.extend_tvar(
                        Ctx.empty,
                        {
                          name: TyVar_Util.renamed("y", 1),
                          in_term: TyVar.of_written("y"),
                          id: TPat.rep_id(tp),
                          written_at: IdTagged.place_of_id(TPat.rep_id(tp)),
                          kind: Abstract,
                          typ_kind: TypKind.Type,
                        },
                      ),
                      ty,
                    ),
                body,
              ),
              name,
            )
            |> rewrap
          | _ => fail("expected a type function")
          };
        check(
          string,
          "printed",
          print_seg(exp_to_segment(written)),
          print_seg(exp_to_segment(renamed)),
        );
      },
    ),
    test_case(
      "type-position keywords (abs, poly, rec) are quoted as labels",
      `Quick,
      () => {
        check(
          bool,
          "abs is not an Exp keyword",
          false,
          Token.is_keyword_for_sort(Sort.Exp, "abs"),
        );
        check(
          bool,
          "poly is not an Exp keyword",
          false,
          Token.is_keyword_for_sort(Sort.Exp, "poly"),
        );
        check(
          bool,
          "rec is not an Exp keyword",
          false,
          Token.is_keyword_for_sort(Sort.Exp, "rec"),
        );
        check(
          bool,
          "abs is a Typ keyword",
          true,
          Token.is_keyword_for_sort(Sort.Typ, "abs"),
        );
        check(
          bool,
          "poly is a Typ keyword",
          true,
          Token.is_keyword_for_sort(Sort.Typ, "poly"),
        );
        check(
          bool,
          "rec is a Typ keyword",
          true,
          Token.is_keyword_for_sort(Sort.Typ, "rec"),
        );
        check(
          bool,
          "typfun is an Exp keyword",
          true,
          Token.is_keyword_for_sort(Sort.Exp, "typfun"),
        );
        let exp_tuple =
          IdTagged.FreshGrammar.Exp.(
            tuple_entries([
              labeled("abs", int(1)),
              labeled("poly", int(2)),
              labeled("rec", int(3)),
            ])
          );
        check(
          string,
          "exp record labels quoted",
          "(`abs`=1, `poly`=2, `rec`=3)",
          print_seg(exp_to_segment(exp_tuple)),
        );
        let typ_tuple =
          IdTagged.FreshGrammar.Typ.(
            prod_entries([
              labeled("abs", int()),
              labeled("poly", bool()),
              labeled("rec", string()),
            ])
          );
        check(
          string,
          "typ record labels quoted",
          "(`abs`=Int, `poly`=Bool, `rec`=String)",
          print_seg(
            TypToSegment.typ_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=exp_to_segment_settings,
              typ_tuple,
            ),
          ),
        );
        /* Function application to `abs` has no space before `(`, while
           parenthesized type-binder lists keep the space after `abs`/`poly`. */
        let abs_call =
          IdTagged.FreshGrammar.Exp.(ap(Forward, var("abs"), int(1)));
        check(
          string,
          "abs(1) has no space before (",
          "abs(1)",
          print_seg(exp_to_segment(abs_call)),
        );
        let abs_parens_binder =
          IdTagged.FreshGrammar.Typ.(
            typ_abs(
              IdTagged.FreshGrammar.TPat.(
                parens(tuple([var("a"), var("b")]))
              ),
              var("a"),
            )
          );
        check(
          string,
          "abs (a, b) -> a keeps space before (",
          "abs (a, b) -> a",
          print_seg(
            TypToSegment.typ_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=exp_to_segment_settings,
              abs_parens_binder,
            ),
          ),
        );
      },
    ),
  ],
);

/* A term printed for editing, `printed`, reads back as the term `input`
   does. */
let reads_back_test = (~settings=?, input: string, printed: string) =>
  test_case(
    input ++ " prints as " ++ printed,
    `Quick,
    () => {
      let settings = Option.value(settings, ~default=exp_to_segment_settings);
      let read = text => Option.value_exn(Parser.to_term(text, ~root=Exp));
      let term = read(input);
      let text =
        print_seg(
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings,
            term,
          ),
        );
      check(string, "printed", printed, text);
      let eq =
        Equality.(
          equality({
            ...syntactic_settings,
            ignore_parens: true,
          })
        );
      check(bool, "read back", true, eq.exp(term, read(text)));
    },
  );

/* The pieces of `(x` with `pieces` typed after it inside `depth` more open
   parentheses, printed from the term `(x` completes to: the printer has to
   take every `)` off again and read the molds of what then follows. */
let strip_open_parens = (~depth: int, pieces: Segment.t) => {
  let seg = Option.value_exn(Parser.to_segment("(x", ~root=Exp));
  let result = CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
  let masks = CanonicalCompletion.masks_of_records(result.shard_records);
  let term = MakeTerm.go_impl(~masks, result.completed_seg).term;
  let mask = List.hd_exn(term.annotation.incomplete) |> snd;
  let ids = List.init(depth, ~f=_ => Id.mk());
  let term = {
    ...term,
    annotation: {
      ...term.annotation,
      incomplete:
        term.annotation.incomplete @ List.map(ids, ~f=id => (id, mask)),
    },
  };
  let nested =
    List.fold_left(ids, ~init=pieces, ~f=(child, id) =>
      [
        Piece.Tile({
          id,
          form: Compound(Parens),
          sort: Exp,
          shards: [0, 1],
          children: [child],
        }),
      ]
    );
  let extended =
    List.map(result.completed_seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile(t) =>
        Piece.Tile({
          ...t,
          children: List.map(t.children, ~f=child => nested @ child),
        })
      | Grout(_)
      | Secondary(_)
      | Projector(_) => p
      }
    );
  () =>
    ExpToSegment.finish(
      ~settings=exp_to_segment_roundtrip_settings,
      Exp(term),
      extended,
    );
};

let hole_operator_tests = (
  "ExpToSegment.HoleOperators",
  [
    test_case("Negative integer at the head of a stuck call", `Quick, () =>
      List.iter(
        [true, false],
        ~f=show_ascriptions => {
          let text =
            result_text(
              ~show_ascriptions,
              ~show_fixpoints=false,
              "let x = -1 in x(3)",
            );
          check(string, "grouped", "(-1)(3)", text);
        },
      )
    ),
    reads_back_test("(a= -5)", "(a= -5)"),
    reads_back_test("debug (x in 1", "debug (x in 1"),
    test_case(
      "A missing type operand prints stably",
      `Quick,
      () => {
        let reprint = text =>
          Option.value_exn(Parser.to_term(text, ~root=Exp))
          |> exp_to_segment
          |> Printer.of_segment(~holes="?");
        let once = reprint("let x : === () = 1 in 1");
        check(string, "second print", once, reprint(once));
      },
    ),
    test_case(
      "A type hole stays one module member",
      `Quick,
      () => {
        let read = t => Option.value_exn(Parser.to_term(t, ~root=Exp));
        let text = "{ type t = (a  b) }";
        let original = read(text);
        let bare =
          Exp.map_term(
            ~f_typ=
              (go, t) =>
                switch (Language.Typ.written_term(t)) {
                | Parens(t) => go(t)
                | _ => go(t)
                },
            original,
          );
        let printed = print_seg(exp_to_segment(bare));
        check(string, "closed before the next item", text, printed);
        check(
          bool,
          "read back",
          true,
          Printed.equal.exp(original, read(printed)),
        );
      },
    ),
    test_case(
      "Standalone type printing keeps a product element open",
      `Quick,
      () => {
        let settings = ExpToSegment.Settings.editable(~inline=true);
        switch (
          Option.value_exn(Parser.to_term("1:[a, (b]", ~root=Exp)).term
        ) {
        | Asc(_, t) =>
          check(
            string,
            "open element",
            "[a, (b]",
            print_seg(
              TypToSegment.typ_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings,
                t,
              ),
            ),
          )
        | _ => fail("expected ascription")
        };
      },
    ),
    test_case(
      "Structural printing skips binder body searches",
      `Quick,
      () => {
        let src = "1:poly a -> poly b -> Int";
        let e = Option.value_exn(Parser.to_term(src, ~root=Exp));
        let before = ExpToSegment.types_searched^;
        ignore(exp_to_segment_roundtrip(e));
        check(int, "type searches", 0, ExpToSegment.types_searched^ - before);
      },
    ),
    /* Two operators side by side do not read as one. */
    reads_back_test("1 !: -2", "1 !: -2"),
    reads_back_test("1: -2", "1:? - 2"),
    reads_back_test("x.a === -1", "x.a === -1"),
    reads_back_test("x.a !: -1", "x.a !: -1"),
    test_case("What follows a field is not read into it", `Quick, () =>
      List.iter(
        [
          ("x.(1)", "x. (1)"),
          ("x.(true)", "x. (true)"),
          ("x.(1.0)", "x. (1.0)"),
          ("x.(())", "x. (())"),
          ("x.(fun y -> y); z", "x. (fun y -> y); z"),
          ("x.(fun y -> y)(2)", "x. (fun y -> y)(2)"),
          ("M.(if true then 1 else 2) + 3", "M. (if true then 1 else 2) + 3"),
          ("(x.(let y = 1 in y), z)", "(x. (let y = 1 in y), z)"),
          ("(_.(type t = Void in x), _)", "(_ . (type t = Void in x), _)"),
          ("1 : T.(rec t -> t) -> Int", "1:T. (rec t -> t) -> Int"),
          /* an operator that binds as tightly as the dot */
          ("(x.a === -1)(y)", "(x.a === -1)(y)"),
          ("(x.a === fun y -> y); z", "(x.a === fun y -> y); z"),
        ],
        ~f=((source, expected)) => {
          let read = text =>
            Option.value_exn(Parser.to_term(text, ~root=Exp));
          let term = read(source);
          let printed =
            Test_Menhir.strip_wrap(term) |> exp_to_segment |> print_seg;
          check(string, "printed", expected, printed);
          check(
            bool,
            "read back",
            true,
            Printed.equal.exp(term, read(printed)),
          );
        },
      )
    ),
    reads_back_test("1 : (A(Int) * Int)", "1:(A(Int) * Int)"),
    reads_back_test("1 !: x", "1 !: x"),
    reads_back_test("(f @< a > = x)", "(f @< a > =x)"),
    /* nor does an invalid token take in the operator after it */
    reads_back_test(
      "? : Void -> ^_^ ... String -> Nat",
      "?:Void -> ^_^ ... String -> Nat",
    ),
    /* An operator of expressions ends the type before it. A literal is none. */
    reads_back_test("fun A : a == x -> x", "fun A:a == x -> x"),
    reads_back_test("1 2 : a 1", "1  2:a  1"),
    reads_back_test(
      "type t = ? ** Int + a in 1",
      "type t = ? ** Int + a in 1",
    ),
    reads_back_test("fun - - x -> 1", "fun - -x -> 1"),
    reads_back_test("fun - - 1 -> 1", "fun - -1 -> 1"),
    roundtrip_test("Two minuses in a pattern", "fun - - 1 -> 1"),
    /* Added parentheses do not cross a delimiter that is missing. */
    reads_back_test("1 : (a > b, c", "1:(a > b, c"),
    reads_back_test("(1 : [a > b, c", "(1:[a > b, c"),
    /* A type's binder that a stray operator took out of its type */
    reads_back_test("1 : (a > (rec u -> a), b", "1:(a > (rec u -> a), b"),
    reads_back_test("1 : (a > [poly u -> a], b", "1:(a > [poly u -> a], b"),
    roundtrip_incomplete_test(
      "Type binder in an expression, spaced",
      "1 : (a > (  rec u -> a  ), b",
    ),
    /* The missing `in` goes where the grout is. */
    reads_back_test("let x = 1 x", "let x = 1 \nx"),
    reads_back_test("type t = Int x", "type t = Int \nx"),
    reads_back_test("module M = 1 1", "module M = 1 \n1"),
    reads_back_test("fun _ 1 : a", "fun _ \n1:a"),
    /* A hole of the completed form goes with its delimiter. */
    test_case(
      "No hole stays where a missing delimiter was",
      `Quick,
      () => {
        let read = seg => AtOnce.written(seg);
        let e =
          read(
            Option.value_exn(
              Parser.to_segment("if 2 then type u = a ; x", ~root=Exp),
            ),
          );
        check(
          bool,
          "the pieces read back",
          true,
          Test_Printed.Law.same_reading(e, read(exp_to_segment(e))),
        );
      },
    ),
    /* A number ends a type, and no parentheses put what follows into it. */
    reads_back_test(
      "1 : rec t -> Int -> 2.5 = ?",
      "(1:rec t -> Int -> 2.5=?)",
    ),
    reads_back_test("1 : rec t -> Int : 2.5 ?", "1:rec t -> Int:2.5  ?"),
    reads_back_test("A : poly u -> Int : 2.5 ?", "A:poly u -> Int:2.5  ?"),
    reads_back_test(
      "fun x : rec t -> Int + 2.5 - ? -> 1",
      "fun (x:rec t -> Int + 2.5 - ?) -> 1",
    ),
    reads_back_test(
      {|fun x : 2.5 = "s" , Int -> 1|},
      {|fun (x:2.5="s", Int) -> 1|},
    ),
    reads_back_test(
      {|fun x : Int + "s" === 1 -> 1|},
      {|fun x:Int + "s" === 1 -> 1|},
    ),
    /* A definition without its `in` in a module, and no parentheses that its
       missing delimiter would cross */
    reads_back_test("{ let x - let y = ? }", "{ let x -  let y = ? }"),
    reads_back_test("1 : a > x ) , 2", "1:a > x), 2"),
    /* Menhir reads no bare sum after a binder. */
    reads_back_test("1 : (rec t -> A + Int)", "1:(rec t -> (A + Int))"),
    /* An operand that is a hole of an operator stays at its own sort. */
    reads_back_test("1 : (a > b === c)", "1:(a > b === c)"),
    reads_back_test("fun x === y === z -> 1", "fun x === y === z -> 1"),
    reads_back_test("fun (x === y) === z -> 1", "fun (x === y) === z -> 1"),
    /* An application before an operator, too. The hole prints as a space. */
    reads_back_test("x:a b(c) === 1", "x:a  b(c) === 1"),
    reads_back_test("f(x) === 1", "f(x) === 1"),
    reads_back_test("fun A(x) === y -> 1", "fun A(x) === y -> 1"),
    reads_back_test("type (a === b) = Int in 1", "type (a === b) = Int in 1"),
    reads_back_test("1 : { x, y, z }", "1:{ x, y, z }"),
    reads_back_test(
      ~settings={
        ...exp_to_segment_settings,
        show_ascriptions: false,
      },
      "type t = { let x : Int } in 1",
      "type t = { let x:Int } in 1",
    ),
    reads_back_test("type a === b = Int in 1", "type a === b = Int in 1"),
    reads_back_test("fun a === -2 -> 1", "fun a === -2 -> 1"),
    reads_back_test("fun - 007 -> 1", "fun -007 -> 1"),
    roundtrip_incomplete_test(
      "Stray test in a list type",
      "1 : [test a -> b]",
    ),
    roundtrip_incomplete_test(
      "Stray test in a nested type",
      "1 : [(test a -> b)]",
    ),
    roundtrip_test("Arrow after an operator in a type", "1 : (a > b -> c)"),
    roundtrip_test("Arrow in a list type", "1 : [a > b -> c]"),
    roundtrip_test("Grouped type binder", "type (a === b) = Int in 1"),
    roundtrip_test(
      "Grouped type binder, spaced",
      "type ( a === b ) = Int in 1",
    ),
    roundtrip_test("Negative pattern in a hole", "fun a === -2 -> 1"),
    roundtrip_test("Negative pattern, spaced", "fun  - #( sign )# 2  -> 1"),
    roundtrip_test("Negative pattern's spelling", "fun -007 -> 1"),
    roundtrip_test(
      "Negative float pattern",
      "case 1. | - 2.50 => 1 | -0. => 2 end",
    ),
    roundtrip_incomplete_test("Arrow in an open type", "1 : (a > b -> c"),
    test_case(
      "Stripping delimiters from a long program",
      `Slow,
      () => {
        let comma: Piece.t =
          Tile({
            id: Id.mk(),
            form: Compound(Comma),
            sort: Exp,
            shards: [0],
            children: [],
          });
        let x: Piece.t =
          Tile({
            id: Id.mk(),
            form: Tok("x"),
            sort: Exp,
            shards: [0],
            children: [],
          });
        let n = Test_LongSegments.n / 2;
        let pieces = List.concat(List.init(n, ~f=_ => [x, comma]));
        /* Leave room for a frame per open parenthesis, but not per piece. */
        List.iter(
          [0, 30],
          ~f=depth => {
            let strip = strip_open_parens(~depth, pieces);
            let printed = ref([]);
            Test_LongSegments.on_limited_stack(() => printed := strip());
            check(
              int,
              "every piece is printed, at one level",
              /* and the `x` and one `(` of `(x` */
              2 * n + depth + 2,
              List.length(printed^),
            );
          },
        );
      },
    ),
  ],
);

/* A form that has its delimiters, with one missing inside it, is an operand like
   any other: the parentheses that the terms around it need are printed, and read
   back. The terms are built here: one that was read has the parentheses that
   were typed, and needs no others. */
module Enclosed = {
  type t =
    | Number(int)
    /* The text of a form that lacks something inside */
    | Form(string)
    | BinOp(Operators.op_bin_num, t, t);

  let form = {
    open QCheck.Gen;
    let unclosed = opener =>
      map2(
        Printf.sprintf("%s%d + %d", opener),
        int_bound(9),
        int_bound(9),
      );
    let inside = (before, after, opener) =>
      map(inner => before ++ inner ++ after, unclosed(opener));
    oneof([
      inside("[2 + ", "]", "("),
      inside("[[", "]]", "("),
      inside("[1, ", "]", "("),
      inside("{ let y = ", " }", "("),
      inside("test ", " end", "("),
      inside("case ", " | _ => 2 end", "("),
      inside("case 1 | _ => ", " end", "("),
      inside("f(", ")", "["),
      inside("let y = ", " in 1", "("),
      inside("let y = ", " in 1", "["),
      inside("if ", " then 2 else 3", "("),
    ]);
  };

  let rec gen = depth => {
    open QCheck.Gen;
    let leaf =
      oneof([
        map(n => Number(n), int_bound(9)),
        map(t => Form(t), form),
      ]);
    depth == 0
      ? leaf
      : oneof_weighted([
          (1, leaf),
          (
            4,
            map3(
              (op, l, r) => BinOp(op, l, r),
              oneof_list([(Plus: Operators.op_bin_num), Minus, Times]),
              gen(depth - 1),
              gen(depth - 1),
            ),
          ),
        ]);
  };

  let read = text => Option.value_exn(Parser.to_term(text, ~root=Exp));

  let rec term = (t: t): Language.Exp.t =>
    switch (t) {
    | Number(n) => IdTagged.FreshGrammar.Exp.int(n)
    | Form(text) => read(text)
    | BinOp(op, l, r) =>
      IdTagged.FreshGrammar.Exp.bin_op(Int(op), term(l), term(r))
    };

  let print = (~inline=true, term) =>
    print_seg(
      ExpToSegment.exp_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings=ExpToSegment.Settings.editable(~inline),
        term,
      ),
    );

  let reads_back = t => {
    let term = term(t);
    List.for_all([true, false], ~f=inline =>
      Printed.equal.exp(term, read(print(~inline, term)))
    );
  };

  let prints_as = (t, text) => {
    check(string, "printed", text, print(term(t)));
    check(bool, "reads back: " ++ text, true, reads_back(t));
  };

  let tests = (
    "ExpToSegment.Enclosed",
    [
      test_case(
        "The parentheses around one are printed",
        `Quick,
        () => {
          prints_as(
            BinOp(
              Times,
              BinOp(Plus, Number(1), Form("[2 + (3]")),
              Number(4),
            ),
            "(1 + [2 + (3]) * 4",
          );
          prints_as(
            BinOp(Plus, Number(1), Form("let y = (b in 1")),
            "1 + (let y = (b in 1)",
          );
        },
      ),
      test_case(
        "Parentheses do not part the braces of a module",
        `Quick,
        () => {
          let text = "module M = { (let x = 1 in x); 2 } in 2";
          check(string, "printed", text, print(read(text)));
        },
      ),
      ...QuickAndSlow.law(
           ~quick=10,
           ~count=400,
           "An operand that lacks a delimiter inside reads back",
           QCheck.make(~print=t => print(term(t)), gen(3)),
           reads_back,
         ),
    ],
  );
};

/* An unfinished program prints on one line as it was typed, and on one or
   several as UnfinishedPrints says: line breaks tell which operand a missing
   delimiter comes before. */
let incomplete_layout_tests = (
  "ExpToSegment.IncompleteLayout",
  List.map(
    [
      "let y",
      "let y = 1",
      "let y = 1\n2",
      "let x in 2",
      "(let y)",
      "f(let y = 1)",
      "if 1",
      "if 1 then 2",
      "if 1 else 2",
      "if true\n1",
      "if 1 then 2\n3",
      "if 1 then let x = 2 in x",
      "let y = if 1 then 2",
      "fun x",
      "fun x -> if 1 then 2",
      "type T",
      "type t = Int",
      "type T = Int\n1",
      "1, 2)",
      "x)\ny)",
      "[1 + (2, 3",
      "(1\n2",
      "case 1 | x => 2\n3",
      "test 1\n2",
      "1:(a > b, c",
      "let x = 1 i 2",
      "let y = 1\n\n+ 2",
      /* A module's item where a type belongs */
      "f @< a\n{ let (x) = 1",
      /* Closing the preceding type moves the brace and its declarations
         to expression position, even with another delimiter missing. */
      "use Int\n{ let (x) = (1); type t",
      "f @< Int\n{ let (x) = (1); type t = (Int); module M = (2",
      "use Int\n{ module M = {}; type t",
      "use Int\n{ let (x) = 1; let (y) = 2; type t = (",
      "if 1 then 2\n\n+ 3",
      "let y = 1\n\n(2)",
      "let y = 1\n\n-2",
      "let y = 1\n\ni",
      "if true then 1\n\ne",
      "{ let _; let y }",
      "{ let x = (1\n\n; x }",
      "let y ?",
      "if ? 1",
      "let x 1, 2 in x",
      "if x 1, 2 else 3",
      "let y = 1\n\n}",
      "(1\n\n]",
      "let x = 1; 2\n\n}",
      "case\n\n)",
      "case\n\n)(",
      "test 1\n\n)",
      "case 1 | let x =",
      "case x | A [1",
      "x then 1 else 2",
      "{ let ( module M = 1",
      "x(\n\n+ 1",
      "{ let x = (\n(1",
      "fun A x)",
      "if x else 1 \nx]",
      "hint\n\n] + 1",
    ],
    ~f=typed =>
    test_case(
      typed,
      `Quick,
      () => {
        let printed = UnfinishedPrints.(print(~inline=true, read(typed)));
        check(
          string,
          "on one line",
          typed,
          Printer.of_segment(
            ~holes="",
            ~concave_holes="",
            ~refractors=[],
            printed,
          ),
        );
        check(
          option(pair(string, string)),
          "no property broken",
          None,
          UnfinishedPrints.broken(typed),
        );
      },
    )
  )
  /* A type hole or parentheses can be added to the text. */
  @ List.map(
      [
        "let z = type T e 1",
        "f @< a\nx.a | x => x.a",
        "typfun t (let A = 1 in 2)",
        "type ( } )",
        "let (w =\n1 in 2",
        "{ let ( () ) = (\n- undefined\ndebug hint undefined test x",
        "typfun x.a, ) let",
        "case | A [ x.a end",
        "type ! ) (",
        "type = ] [ 1",
        "@< 1 ) module",
        "( x )\n\nlet t = 1 in\nx )",
        "forall\ntrue\n\ntype u = String",
      ],
      ~f=typed =>
      test_case(typed, `Quick, () =>
        check(
          option(pair(string, string)),
          "no property broken",
          None,
          UnfinishedPrints.broken(typed),
        )
      )
    )
  @ [
    /* The missing close ends at the line break. The next module item
       gets its semicolon back, just as after an unfinished let. */
    test_case(
      "A module item after an unfinished type gets its semicolon",
      `Quick,
      () => {
        let typed = "{ type u = (a\nx }";
        let printed = UnfinishedPrints.(print(~inline=true, read(typed)));
        check(
          string,
          "separate items",
          "{ type u = (a\n\n; x }",
          UnfinishedPrints.text(~hole="", printed),
        );
        check(
          option(pair(string, string)),
          "no property broken",
          None,
          UnfinishedPrints.broken(typed),
        );
      },
    ),
    /* ProjectorInfo prints unknown types as `?` tiles. */
    test_case(
      "A `?` is printed where it was typed only",
      `Quick,
      () => {
        let settings = {
          ...ExpToSegment.Settings.editable(~inline=true),
          show_unknown_as_hole: false,
        };
        List.iter(
          ["type T", "type T in 2", "type T = ?", "type T = ? in 2"], ~f=text =>
          check(
            string,
            text,
            text,
            print_seg(
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings,
                Option.value_exn(Parser.to_term(text, ~root=Exp)),
              ),
            ),
          )
        );
      },
    ),
    test_case(
      "A long program after an incomplete form",
      `Slow,
      () => {
        let seg =
          Option.value_exn(Parser.to_segment("let y = 1", ~root=Exp));
        let term = AtOnce.written(seg);
        let (before, after) = term.annotation.secondary;
        let spaces =
          List.init(50_000, ~f=_ =>
            Language.Secondary.{
              id: Id.mk(),
              content: Whitespace(" "),
            }
          );
        let term = {
          ...term,
          annotation: {
            ...term.annotation,
            secondary: (before, after @ spaces),
          },
        };
        let printed = exp_to_segment_roundtrip(term);
        check(
          int,
          "every space is printed, after the one tile",
          List.length(seg) + 50_000,
          List.length(printed),
        );
      },
    ),
  ],
);

/* A type that a hole leaves in an expression, beside and around an operator no
   form has, and a constructor's argument against an operator before
   parentheses: the print reads back, and the pieces keep ids and molds. */
let stranded_type_tests = (
  "ExpToSegment.StrandedTypes",
  List.concat_map(
    [
      "x:a b(c) + 1",
      "x:a b.c + 1",
      "x:a b(c).d",
      "type T = + A === (Int) in 1",
      "type T = + A(Int",
      "x:a b(c) === 1",
      "x:a === b(c) + 1",
      "x:a === b(c)",
      "x:a [b] === 1",
      "x:a === [b] + 1",
      "x:a b.c === 1",
      "x:a === b.c + 1",
      "x:a b(c).d === 1",
      "x:a === b(c).d",
      "type T = + A(Int) === B in 1",
      "type T = + A === (Int) + B in 1",
      "type T = + A(Int) + B === C in 1",
      "type T = + A === (Int",
      "type T = + A(Int === b",
    ],
    ~f=text =>
    [
      test_case(
        "reads back: " ++ text,
        `Slow,
        () => {
          let read = text =>
            Option.value_exn(Parser.to_term(text, ~root=Exp));
          let term = read(text);
          let eq =
            Equality.(
              equality({
                ...syntactic_settings,
                ignore_parens: true,
              })
            );
          let printed = print_seg(exp_to_segment(term));
          check(bool, printed, true, eq.exp(term, read(printed)));
        },
      ),
      roundtrip_incomplete_test(
        ~speed_level=`Slow,
        "as typed: " ++ text,
        text,
      ),
    ]
  ),
);

/* The spelling MakeTerm records on an explicit hole or unknown operator. */
let with_hole_lexeme = (op, t: IdTagged.t(_)) => {
  ...t,
  annotation: {
    ...t.annotation,
    lexeme: Some(op),
  },
};

/* The operands of an operator hole (concave grout, printed `⧖`) are
   parenthesized at its precedence (#2953), so the printed text reparses
   with the hole where it was rather than, e.g., inside an else branch. */
let operator_hole_operand_tests = {
  let unit = Exp.fresh(Tuple([]));
  let hole = (xs: list(Any.t)) => Exp.fresh(MultiHole(xs));
  let var = x => Pat.fresh(Var(x));
  let int = n => Exp.fresh(Atom(Int(Util.Bigint.of_int(n))));
  let fun_x = Exp.fresh(Fun(var("x"), Exp.fresh(Var("x")), None, None));
  /* `(a + b) * c`, two operators that a type binder has not */
  let malformed_binder = {
    let hole = (op, l: TPat.t, r: TPat.t) =>
      TPat.fresh(MultiHole([TPat(l), TPat(r)])) |> with_hole_lexeme(op);
    let var = x => TPat.fresh(Var(TyVar.of_written(x)));
    hole("*", hole("+", var("a"), var("b")), var("c"));
  };
  let evar = x => Exp.fresh(Var(x));
  let fun_ = p => Exp.fresh(Fun(p, unit, None, None));
  let prefix = (op, p) =>
    Pat.fresh(MultiHole([Pat(p)])) |> with_hole_lexeme(op);
  let sum_a =
    IdTagged.FreshGrammar.Typ.sum([
      ConstructorMap.Variant("A", ConstructorMap.empty_variant_ann, None),
    ]);
  let tvar = x => Typ.fresh(Var(TyVar.of_written(x)));
  let f_y = Exp.fresh(Ap(Forward, evar("f"), evar("y")));
  let arrow = (l, r) => hole([Exp(l), Exp(r)]) |> with_hole_lexeme("->");
  /* An expression where a label should be */
  let no_label = e => IdTagged.FreshGrammar.Label.multi_hole([Exp(e)]);
  let typ_hole = (xs: list(Any.t)) =>
    Typ.fresh(Unknown(Hole(MultiHole(xs))));
  /* The annotations of a hole that is an application, and of its `(…)` */
  let stranded_ap = mk => {
    let id = Id.mk();
    IdTagged.IdTag.(mk_internal([id]), hole_parens(id)) |> mk;
  };
  let exp_ap = (head: Exp.t, arg: Exp.t): Exp.t =>
    stranded_ap(((ann, parens)) =>
      {
        ...
          hole([
            Exp(head),
            Exp({
              ...Exp.fresh(Parens(arg)),
              annotation: parens,
            }),
          ]),
        annotation: ann,
      }
    );
  let prints_with_hole_as =
      (~settings=exp_to_segment_settings, name, expected, exp) =>
    test_case(
      name,
      `Quick,
      () => {
        let seg =
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings,
            exp,
          );
        let printed =
          Printer.of_segment(
            ~holes="?",
            ~concave_holes=Token.concave_hole_marker,
            ~refractors=[],
            seg,
          );
        check(string, "printed", expected, printed);
        /* The editor reads the segment itself: this fails if two pieces side
           by side do not fit. */
        ignore(MakeTerm.go(seg));
      },
    );
  /* Elaboration drops a type's parentheses, and the print has to put them back:
     without, the `-> Bool` of the first is the function's. */
  let elaborated =
    List.map(
      [
        ("1 : (fun x -> x) -> Bool", "1:(fun x -> x) -> Bool"),
        ("1 : (f 1) -> Bool", "1:(f ⧖1) -> Bool"),
        ("1 : Int -> (f 1)", "1:Int -> (f ⧖1)"),
        ("1 : (rec t -> fun x -> x) -> Bool", "1:(fun x -> x) -> Bool"),
        ("1 : (f === 1) -> Bool", "1:(f === 1) -> Bool"),
        ("1 : f === 1", "1:f === 1"),
        ("fun x : (f 1) -> x", "fun x:(f ⧖1):? -> x"),
        ("fun x : (fun y -> y) -> x", "fun (x:fun y -> y):? -> x"),
        (
          "fun x : (rec t -> (f 1)) -> x",
          /* It does not come back to itself, so it is its body. */
          "fun x:(f ⧖1):(f ⧖1) -> x",
        ),
        (
          "fun x : (Int -> (fun y -> y)) -> x",
          "fun ((x:Int -> fun y -> y):Int -> fun y -> y) -> x",
        ),
        (
          "fix x : (Int -> (fun y -> y)) -> 1",
          "fix (x:Int -> fun y -> y) -> 1:Int -> fun y -> y",
        ),
      ],
      ~f=((text, expected)) =>
      prints_with_hole_as(
        "elaborated: " ++ text,
        expected,
        Test_Evaluator_Prelude.(elaborate(parse_exp(text))),
      )
    );
  /* As the stepper and results print, which spell each literal anew. */
  let without_spelling =
    List.map(
      [
        "fun - - 0 -> 1",
        "fun - - - 0 -> 1",
        "case 0 | - - 0 => 1 end",
        "fun -0 -> 1",
      ],
      ~f=text =>
      test_case(
        "without its spelling: " ++ text,
        `Quick,
        () => {
          let settings = {
            ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.off),
            fold_fn_bodies: `NoFold,
          };
          let e = Test_Printed.read(text);
          let printed =
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings,
              e,
            )
            |> Printer.of_segment(
                 ~holes="?",
                 ~concave_holes=Token.concave_hole_marker,
                 ~refractors=[],
               );
          check(
            Test_Evaluator_Prelude.testable_exp(),
            "reads back: " ++ printed,
            e,
            Test_Printed.read(printed),
          );
        },
      )
    );
  (
    "ExpToSegment: operator hole operands",
    [
      prints_with_hole_as(
        ~settings=ExpToSegment.Settings.editable(~inline=true),
        "empty hole piece beside another piece",
        "1 ⧖?",
        hole([Exp(int(1)), Exp(Exp.fresh(EmptyHole))]),
      ),
      prints_with_hole_as(
        ~settings=ExpToSegment.Settings.editable(~inline=true),
        "internal unknown type piece beside another piece",
        "():(() ⧖?)",
        Exp.fresh(
          Asc(
            unit,
            typ_hole([
              Typ(Typ.fresh(Prod([]))),
              Typ(Typ.fresh(Unknown(Internal))),
            ]),
          ),
        ),
      ),
      prints_with_hole_as(
        "if operand",
        "(if () then ? else ()) ⧖()",
        hole([
          Exp(Exp.fresh(If(unit, Exp.fresh(EmptyHole), unit))),
          Exp(unit),
        ]),
      ),
      prints_with_hole_as(
        "sequence operand",
        "((); ()) ⧖()",
        hole([Exp(Exp.fresh(Seq(unit, unit))), Exp(unit)]),
      ),
      prints_with_hole_as(
        "right-hand operand",
        "3 ⧖fun x -> x",
        hole([Exp(int(3)), Exp(fun_x)]),
      ),
      /* Structural mode emits only the parens in the term */
      prints_with_hole_as(
        ~settings={
          ...exp_to_segment_settings,
          parenthesization: Structural,
        },
        "structural",
        "fun x -> x ⧖3",
        hole([Exp(fun_x), Exp(int(3))]),
      ),
      /* A hole carrying an operator lexeme prints that operator between
         its operands, so they are parenthesized at its precedence, not
         at concave grout's: here `*` binds tighter than `::` */
      prints_with_hole_as(
        "defined infix op lexeme",
        "fun (x:: xs) * y -> ()",
        Exp.fresh(
          Fun(
            Pat.fresh(
              MultiHole([
                Pat(Pat.fresh(Cons(var("x"), var("xs")))),
                Pat(var("y")),
              ]),
            )
            |> with_hole_lexeme("*"),
            unit,
            None,
            None,
          ),
        ),
      ),
      /* An unknown op is molded at max precedence (Form.unmolded_mold):
         compound operands are wrapped, atoms are not */
      prints_with_hole_as(
        "unknown infix op lexeme",
        "(1 + 2) @@@ 3",
        hole([
          Exp(Exp.fresh(BinOp(Int(Plus), int(1), int(2)))),
          Exp(int(3)),
        ])
        |> with_hole_lexeme("@@@"),
      ),
      prints_with_hole_as(
        "stranded prefix op lexeme",
        "fun -(x:: xs) -> ()",
        Exp.fresh(
          Fun(
            Pat.fresh(
              MultiHole([Pat(Pat.fresh(Cons(var("x"), var("xs"))))]),
            )
            |> with_hole_lexeme("-"),
            unit,
            None,
            None,
          ),
        ),
      ),
      prints_with_hole_as(
        "nested pattern hole operand",
        "fun (x ⧖y) ⧖z -> ()",
        {
          let pat_hole = (xs: list(Any.t)) => Pat.fresh(MultiHole(xs));
          Exp.fresh(
            Fun(
              pat_hole([
                Pat(pat_hole([Pat(var("x")), Pat(var("y"))])),
                Pat(var("z")),
              ]),
              unit,
              None,
              None,
            ),
          );
        },
      ),
      prints_with_hole_as(
        "forall type operand",
        "():((poly a -> a) ⧖Bool)",
        Exp.fresh(
          Asc(
            unit,
            Typ.fresh(
              Unknown(
                Hole(
                  MultiHole([
                    Typ(
                      Typ.fresh(
                        Poly(
                          TPat.fresh(Var(TyVar.of_written("a"))),
                          Typ.fresh(Var(TyVar.of_written("a"))),
                        ),
                      ),
                    ),
                    Typ(Typ.fresh(Atom(Bool))),
                  ]),
                ),
              ),
            ),
          ),
        ),
      ),
      /* An unknown op in a type: the arrow operand binds looser than
         `@@@`, so it is wrapped rather than reparsed as
         `Int -> (Int @@@ Bool)` */
      prints_with_hole_as(
        "unknown infix op lexeme in a type",
        "():(Int -> Int) @@@ Bool",
        Exp.fresh(
          Asc(
            unit,
            Typ.fresh(
              Unknown(
                Hole(
                  MultiHole([
                    Typ(
                      Typ.fresh(
                        Arrow(Typ.fresh(Atom(Int)), Typ.fresh(Atom(Int))),
                      ),
                    ),
                    Typ(Typ.fresh(Atom(Bool))),
                  ]),
                ),
              ),
            )
            |> Grammar.written
            |> with_hole_lexeme("@@@")
            |> Grammar.typ,
          ),
        ),
      ),
      /* On the left of the hole its first piece leaves an application open,
         which binds looser than `->` and `.` here */
      prints_with_hole_as(
        "application first in a hole",
        "x -> (f(y) -> z)",
        arrow(evar("x"), arrow(f_y, evar("z"))),
      ),
      prints_with_hole_as(
        "application first in a projected hole",
        "a. (f(y) -> z)",
        Exp.fresh(Dot(evar("a"), no_label(arrow(f_y, evar("z"))))),
      ),
      /* A stranded `(…)` is an application: a type's binds tighter than a
         term's */
      prints_with_hole_as(
        "stranded application of an arrow",
        "1:(a -> b)(c)",
        Exp.fresh(
          Asc(
            int(1),
            stranded_ap(ann =>
              Grammar.typ({
                ...
                  Grammar.written(
                    typ_hole([
                      Typ(Typ.fresh(Arrow(tvar("a"), tvar("b")))),
                      Typ(
                        Grammar.typ({
                          term: Parens(tvar("c")),
                          annotation: snd(ann),
                        }),
                      ),
                    ]),
                  ),
                annotation: fst(ann),
              })
            ),
          ),
        ),
      ),
      prints_with_hole_as(
        "stranded application of a sum",
        "(1 + 2)(3)",
        exp_ap(Exp.fresh(BinOp(Int(Plus), int(1), int(2))), int(3)),
      ),
      prints_with_hole_as(
        "stranded application, projected",
        "a. (1(2))",
        Exp.fresh(Dot(evar("a"), no_label(exp_ap(int(1), int(2))))),
      ),
      prints_with_hole_as(
        "forms where a label should be",
        "(a + b=1, (let x = 1 in x)=2)",
        IdTagged.FreshGrammar.(
          Exp.tuple_entries([
            Exp.labeled'(
              no_label(Exp.bin_op(Int(Plus), evar("a"), evar("b"))),
              Exp.int(1),
            ),
            Exp.labeled'(
              no_label(Exp.let_(Pat.var("x"), Exp.int(1), Exp.var("x"))),
              Exp.int(2),
            ),
          ])
        ),
      ),
      prints_with_hole_as(
        "sum after a type",
        "1:(Int ⧖a + b)",
        Exp.fresh(
          Asc(
            int(1),
            typ_hole([
              Typ(Typ.fresh(Atom(Int))),
              Typ(
                Grammar.typ({
                  term: Sum([BadEntry(tvar("a")), BadEntry(tvar("b"))]),
                  annotation: IdTagged.IdTag.mk_internal([Id.mk()]),
                }),
              ),
            ]),
          ),
        ),
      ),
      prints_with_hole_as(
        "type binder's pieces",
        "typfun (a + b) * c -> 1",
        Exp.fresh(TypFun(malformed_binder, int(1), None)),
      ),
      prints_with_hole_as(
        "pieces of the binder of `abs`",
        "1:(abs (a + b) * c -> A)",
        Exp.fresh(
          Asc(int(1), Typ.fresh(TypAbs(malformed_binder, tvar("A")))),
        ),
      ),
      /* Each level is looked at once: twice, these would take hours */
      prints_with_hole_as(
        "holes nested on the right",
        String.concat(List.init(50, ~f=_ => "a -> ")) ++ "x",
        Fn.apply_n_times(~n=50, arrow(evar("a")), evar("x")),
      ),
      test_case(
        "many holes nested on the right print in linear time",
        `Quick,
        () => {
          let n = 300;
          let deep = Fn.apply_n_times(~n, arrow(evar("a")), evar("x"));
          ExpToSegment.holes_searched := 0;
          let _: Segment.t =
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=ExpToSegment.Settings.editable(~inline=true),
              deep,
            );
          check(
            bool,
            "linear visits",
            true,
            ExpToSegment.holes_searched^ <= 2 * n,
          );
        },
      ),
      prints_with_hole_as(
        "holes nested on the left",
        String.make(49, '(')
        ++ "x"
        ++ String.concat(List.init(49, ~f=_ => " -> a)"))
        ++ " -> a",
        Fn.apply_n_times(~n=50, l => arrow(l, evar("a")), evar("x")),
      ),
      prints_with_hole_as(
        "holes nested alone",
        "fun x -> ()",
        Exp.fresh(
          Fun(
            Fn.apply_n_times(
              ~n=50,
              p => Pat.fresh(MultiHole([Pat(p)])),
              var("x"),
            ),
            unit,
            None,
            None,
          ),
        ),
      ),
      prints_with_hole_as(
        "holes nested behind prefix operators",
        "fun " ++ String.concat(List.init(49, ~f=_ => "- ")) ++ "-x -> ()",
        fun_(Fn.apply_n_times(~n=50, prefix("-"), var("x"))),
      ),
      /* Operators side by side would read as one. One that is a whole term gets
         operands, for MakeTerm to read it. */
      prints_with_hole_as(
        "minus before a negative literal",
        "- -2",
        hole([Exp(int(-2))]) |> with_hole_lexeme("-"),
      ),
      prints_with_hole_as(
        "ascription before a negative literal",
        "1: -2",
        Exp.fresh(Asc(int(1), typ_hole([Exp(int(-2))]))),
      ),
      prints_with_hole_as(
        "operator as a pattern's label",
        "fun (?!:? =x) -> ()",
        fun_(
          IdTagged.FreshGrammar.(
            Pat.tuple_entries([
              Pat.labeled'(Label.invalid("!:"), Pat.var("x")),
            ])
          ),
        ),
      ),
      prints_with_hole_as(
        "operator as a type's label",
        "1:(?!:? =a)",
        Exp.fresh(
          Asc(
            int(1),
            IdTagged.FreshGrammar.(
              Typ.prod_entries([
                Typ.labeled'(Label.invalid("!:"), Typ.var("a")),
              ])
            ),
          ),
        ),
      ),
      /* Molded without a look at the grout before them, the minus, the sum's
         plus and the stray operator would have no operand on one side */
      prints_with_hole_as(
        "prefix operator after grout",
        "fun a ⧖-x -> ()",
        fun_(
          Pat.fresh(
            MultiHole([Pat(var("a")), Pat(prefix("-", var("x")))]),
          ),
        ),
      ),
      prints_with_hole_as(
        "sum after a stray operator",
        "1:(1 !: + A)",
        Exp.fresh(
          Asc(
            int(1),
            typ_hole([
              Typ(Typ.fresh(Unknown(Hole(Invalid("1"))))),
              Typ(sum_a),
            ])
            |> Grammar.written
            |> with_hole_lexeme("!:")
            |> Grammar.typ,
          ),
        ),
      ),
      prints_with_hole_as(
        "sum after a stray operator and grout",
        "1:(a > b ⧖+ A)",
        Exp.fresh(
          Asc(
            int(1),
            typ_hole([
              Typ(
                typ_hole([Typ(tvar("a")), Typ(tvar("b"))])
                |> Grammar.written
                |> with_hole_lexeme(">")
                |> Grammar.typ,
              ),
              Typ(sum_a),
            ]),
          ),
        ),
      ),
    ]
    @ elaborated
    @ without_spelling
    @ [
      /* evaluating takes the whitespace out of the term, not of its spelling */
      prints_with_hole_as(
        "evaluated: a minus before a zero",
        "fun - -0:? -> 1",
        Test_Evaluator_Prelude.(
          evaluate(elaborate(parse_exp("fun - - 0 -> 1")))
        ),
      ),
    ],
  );
};

/* ===== Floats read back ===== */

/* Expressions with the floats `f` and `g` in them, and the float each is. */
let float_contexts: list((string, (float, float) => (Exp.t, float))) =
  IdTagged.FreshGrammar.[
    ("alone", (f, _) => (Exp.float(f), f)),
    (
      "left of -.",
      (f, g) => (
        Exp.bin_op(Float(Minus), Exp.float(f), Exp.float(g)),
        f -. g,
      ),
    ),
    (
      "right of -.",
      (f, g) => (
        Exp.bin_op(Float(Minus), Exp.float(g), Exp.float(f)),
        g -. f,
      ),
    ),
    (
      "raised",
      (f, g) => (
        Exp.bin_op(Float(Power), Exp.float(f), Exp.float(g)),
        Float.(f ** g),
      ),
    ),
    (
      "an argument",
      (f, _) => (
        Exp.ap(
          Forward,
          Exp.fn(Pat.var("x"), Exp.var("x"), None, None),
          Exp.float(f),
        ),
        f,
      ),
    ),
    ("negated", (f, _) => (Exp.un_op(Float(Minus), Exp.float(f)), -. f)),
    (
      "negated twice",
      (f, _) => (
        Exp.un_op(Float(Minus), Exp.un_op(Float(Minus), Exp.float(f))),
        f,
      ),
    ),
    (
      "a negated difference",
      (f, g) => (
        Exp.un_op(
          Float(Minus),
          Exp.bin_op(Float(Minus), Exp.float(f), Exp.float(g)),
        ),
        -. (f -. g),
      ),
    ),
    (
      "negated, then multiplied",
      (f, g) => (
        Exp.bin_op(
          Float(Times),
          Exp.un_op(Float(Minus), Exp.float(f)),
          Exp.float(g),
        ),
        -. f *. g,
      ),
    ),
    (
      "a negation subtracted",
      (f, g) => (
        Exp.bin_op(
          Float(Minus),
          Exp.float(g),
          Exp.un_op(Float(Minus), Exp.float(f)),
        ),
        g -. (-. f),
      ),
    ),
    (
      "a negated sum",
      (f, g) => (
        Exp.un_op(
          Float(Minus),
          Exp.parens(Exp.bin_op(Float(Plus), Exp.float(f), Exp.float(g))),
        ),
        -. (f +. g),
      ),
    ),
    (
      "a negation raised",
      (f, g) => (
        Exp.bin_op(
          Float(Power),
          Exp.un_op(Float(Minus), Exp.float(f)),
          Exp.float(g),
        ),
        Float.(-. f ** g),
      ),
    ),
    (
      "raised to a negation",
      (f, g) => (
        Exp.bin_op(
          Float(Power),
          Exp.float(g),
          Exp.un_op(Float(Minus), Exp.float(f)),
        ),
        Float.(g ** (-. f)),
      ),
    ),
    (
      "a negated power",
      (f, g) => (
        Exp.un_op(
          Float(Minus),
          Exp.bin_op(Float(Power), Exp.float(f), Exp.float(g)),
        ),
        -. Float.(f ** g),
      ),
    ),
    (
      "a negated variable of a known type",
      (f, _) => (
        Exp.let_(
          Pat.var("x"),
          Exp.float(f),
          Exp.un_op(Float(Minus), Exp.var("x")),
        ),
        -. f,
      ),
    ),
    /* An operand of unknown type: only where a float is expected, here by
       `*.`, is its negation a float's, as `use Int` is the default */
    (
      "a negated variable of an unknown type",
      (f, _) => (
        Exp.ap(
          Forward,
          Exp.fn(
            Pat.var("x"),
            Exp.bin_op(
              Float(Times),
              Exp.un_op(Float(Minus), Exp.var("x")),
              Exp.float(1.0),
            ),
            None,
            None,
          ),
          Exp.float(f),
        ),
        -. f,
      ),
    ),
    (
      "a negated application of an unknown type",
      (f, _) => (
        Exp.bin_op(
          Float(Times),
          Exp.un_op(
            Float(Minus),
            Exp.ap(
              Forward,
              Exp.parens(Exp.fn(Pat.var("x"), Exp.var("x"), None, None)),
              Exp.float(f),
            ),
          ),
          Exp.float(1.0),
        ),
        -. f,
      ),
    ),
    (
      "a negated application of a known type",
      (f, _) => (
        Exp.un_op(
          Float(Minus),
          Exp.ap(
            Forward,
            Exp.parens(
              Exp.fn(
                Pat.asc(Pat.var("x"), Typ.float()),
                Exp.var("x"),
                None,
                None,
              ),
            ),
            Exp.float(f),
          ),
        ),
        -. f,
      ),
    ),
    /* NaN has no float literal syntax, so pattern and shadowing contexts
       substitute 0.0 for NaN while still covering both infinities. */
    (
      "in a case pattern",
      (f, _) => {
        let f = Float.is_nan(f) ? 0.0 : f;
        (
          Exp.match(
            Exp.float(0.0),
            [
              (Pat.float(f), Exp.float(1.0)),
              (Pat.wild(), Exp.float(2.0)),
            ],
          ),
          Util.FloatUtil.same(f, 0.0) ? 1.0 : 2.0,
        );
      },
    ),
    (
      "under a shadowing binder",
      (f, _) => {
        let f = Float.is_nan(f) ? 0.0 : f;
        (
          Exp.let_(
            Pat.var("infinity"),
            Exp.float(0.0),
            Exp.let_(
              Pat.var("neg_infinity"),
              Exp.float(0.0),
              Exp.float(f),
            ),
          ),
          f,
        );
      },
    ),
  ];

/* `text` parsed and elaborated, as a program is read */
let elaborated = (text: string): Exp.t =>
  switch (Parser.to_term(text, ~root=Exp)) {
  | Some(term) => snd(StandaloneProgram.statics_and_elab(term))
  | None => Alcotest.fail("Failed to parse " ++ text)
  };

/* Any 64 bits, and the values that are seldom among them. */
let gen_float: QCheck.Gen.t(float) =
  QCheck.Gen.(
    oneof([
      float,
      oneof_list([
        0.0,
        (-0.0),
        1.0,
        (-1.5),
        1e22,
        5e-324,
        (-5e-324),
        Float.max_finite_value,
        Float.infinity,
        Float.neg_infinity,
        Float.nan,
      ]),
    ])
  );

let float_text_tests = (
  "ExpToSegment.Floats",
  [
    test_case(
      "a float negation keeps its minus where the operand shows it is a float",
      `Quick,
      () =>
      List.iter(
        [
          ("fun y -> -1.5", true),
          ("fun y -> -(y +. 1.0)", true),
          ("fun y -> -(-(1.5))", true),
          ("fun y -> 2.0 **. -1.5", true),
          ("fun y -> -1.5 **. 2.0", true),
          ("use Int in fun y -> -1.5", true),
          /* floats by their types, or by what is around them */
          ("fun x : Float -> -x", false),
          ("fun y -> -(fun x : Float -> x)(y)", false),
          ("fun x -> 1.0 +. -x", false),
        ],
        ~f=((source, kept)) => {
          let term = elaborated(source);
          let text = as_result(term);
          check(
            bool,
            source ++ " printed " ++ text,
            kept,
            !String.is_substring(text, ~substring="-0.0"),
          );
          check(
            bool,
            text ++ " reads back as the same term",
            kept,
            Exp.fast_equal(term, elaborated(text)),
          );
        },
      )
    ),
    test_case(
      "a float's spelling is kept only if it spells the same float",
      `Quick,
      () => {
        let printed = (f: float, lexeme: string) =>
          print_seg(
            exp_to_segment({
              term: Atom(Float(f)),
              annotation: {
                ...IdTagged.IdTag.fresh(),
                lexeme: Some(lexeme),
              },
            }),
          );
        check(string, "-0.0 written 0.0", "-0.0", printed(-0.0, "0.0"));
        check(string, "0.0 written -0.0", "0.0", printed(0.0, "-0.0"));
        check(string, "the same float", "0.00", printed(0.0, "0.00"));
      },
    ),
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="a float in an expression prints as text that evaluates to it",
        ~count=1000,
        QCheck.make(
          ~print=
            (((name, context), f, g)) =>
              Printf.sprintf(
                "%s, f = %h, g = %h: %s",
                name,
                f,
                g,
                as_result(fst(context(f, g))),
              ),
          QCheck.Gen.(
            triple(oneof_list(float_contexts), gen_float, gen_float)
          ),
        ),
        (((_, context), f, g)) => {
          let (term, float) = context(f, g);
          /* the equality of float atoms is `FloatUtil.same` */
          let is_it = term =>
            Exp.fast_equal(
              DHExp.strip_ascriptions(value_of(term)),
              IdTagged.FreshGrammar.Exp.float(float),
            );
          is_it(term)
          && (
            switch (Parser.to_term(as_result(term), ~root=Exp)) {
            | Some(read) => is_it(read)
            | None => false
            }
          );
        },
      ),
    ),
  ],
);

/* A negative number as evaluation leaves one: a single atom. */
type negative =
  | Int(int)
  | SInt(int)
  | Float(float)
  | ZeroSpelledMinus;

/* How the number stands at its place. A pattern has no unary minus, so a
   negated number is left alone there. */
type use =
  | Alone
  | Called
  | Negated;

/* [e] with the node in place [at] replaced, counting expressions and
   patterns in the order of map_term; and how many places there are. The `_`
   of a partial application is no place: without it that is a plain call. */
let replace_at = (at, ~exp, ~pat, e: Language.Exp.t) => {
  let seen = ref(0);
  let next = () => {
    let i = seen^;
    incr(seen);
    i == at;
  };
  let e =
    Language.Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | Deferral(_) => e
          | _ => next() ? exp : continue(e)
          },
      ~f_pat=(continue, p) => next() ? pat : continue(p),
      e,
    );
  (e, seen^);
};

/* The number's atom in an expression, the negation that its text reads as,
   and both of these as patterns, where the text reads as the atom. */
let negative_terms = (n: negative) => {
  open IdTagged.FreshGrammar;
  let atom = (a: Language.Atom.t) => (Exp.basic(a), Pat.basic(a));
  let (exp, pat, digits) =
    switch (n) {
    | Int(n) =>
      let (e, p) = atom(Int(Util.Bigint.of_int(- n)));
      (e, p, Exp.int(n));
    | SInt(n) =>
      let (e, p) = atom(SInt(- n));
      (e, p, Exp.int(n));
    | Float(f) =>
      let (e, p) = atom(Float(-. f));
      (e, p, Exp.float(f));
    | ZeroSpelledMinus =>
      let (e, p) = atom(Int(Util.Bigint.zero));
      let spelled = (a: IdTagged.IdTag.t) => {
        ...a,
        lexeme: Some("-0"),
      };
      (
        {
          ...e,
          annotation: spelled(e.annotation),
        },
        {
          ...p,
          annotation: spelled(p.annotation),
        },
        Exp.int(0),
      );
    };
  (exp, Exp.un_op(Int(Minus), digits), pat);
};

/* [program] with the number at place [at], and the term that it prints to:
   [None] for the number's own reading, [Some(e)] for [e] in its stead. */
let with_number = (program, ~at, ~use, ~exp, ~pat) => {
  open IdTagged.FreshGrammar;
  let (exp, pat) =
    switch (use) {
    | Alone => (exp, pat)
    | Called => (
        Exp.ap(Forward, exp, Exp.var("w")),
        Pat.ap(pat, Pat.var("w")),
      )
    | Negated => (Exp.un_op(Int(Minus), exp), pat)
    };
  fst(replace_at(at, ~exp, ~pat, program));
};

/* The two ways a term is written into a program. */
let written = [
  (
    "on one line",
    e =>
      ExpToSegment.exp_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings=ExpToSegment.Settings.editable(~inline=true),
        e,
      ),
  ),
  (
    "formatted",
    e =>
      PrettySegment.prettify(
        ~width=20,
        ExpToSegment.exp_to_segment(
          ~ctx=ExpToSegment.in_scope_everywhere,
          ~settings=ExpToSegment.Settings.editable(~inline=false),
          e,
        ),
      ),
  ),
];

/* The text that [print] makes of [term] reads back as [expected]. */
let prints_to_read_as = (print, term, expected) =>
  Printed.equal.exp(
    expected,
    Test_Evaluator_Prelude.parse_exp(print_seg(print(term))),
  );

/* Wherever a negative number stands in a program, alone, called or negated,
   the print reads back with the minus on that number: as the negation of its
   digits in an expression, as the number itself in a pattern. */
let negative_number_keeps_its_minus = (print, program, ~at, ~use, n) => {
  let (exp, negation, pat) = negative_terms(n);
  prints_to_read_as(
    print,
    with_number(program, ~at, ~use, ~exp, ~pat),
    with_number(program, ~at, ~use, ~exp=negation, ~pat),
  );
};

let negative_numbers = {
  let gen_number =
    QCheck.Gen.(
      oneof([
        map(n => Int(n), int_range(1, 9)),
        map(n => SInt(n), int_range(1, 9)),
        map(
          f => Float(f),
          oneof_list([0.0, 1.0, 2.5, 1e-7, 1e22, Float.max_finite_value]),
        ),
        return(ZeroSpelledMinus),
      ])
    );
  let cases = (~fuel, ~size) =>
    QCheck.triple(
      QCheck.make(gen_number),
      QCheck.pair(
        QCheck.int_bound(999),
        QCheck.oneof_list([Alone, Called, Negated]),
      ),
      QCheck_Util.arb_exp_full(~fuel, ~size, ()),
    );
  let no_place = QuickAndSlow.aim("programs without a position for a number");
  QuickAndSlow.law(
    ~aims=[no_place],
    ~quick=12,
    ~count=600,
    ~slow_cases=cases(~fuel=5, ~size=10),
    "a negative number keeps its minus wherever it stands",
    cases(~fuel=2, ~size=5),
    ((n, (place, use), program)) => {
      let program = QCheck_Util.for_printing(program);
      open IdTagged.FreshGrammar;
      let (_, places) =
        replace_at(-1, ~exp=Exp.var("w"), ~pat=Pat.var("w"), program);
      /* The root alone may be a deferral. It must keep its argument slot. */
      if (places == 0) {
        QuickAndSlow.discard(no_place);
      };
      let at = place mod places;
      List.for_all(written, ~f=((name, print)) =>
        negative_number_keeps_its_minus(print, program, ~at, ~use, n)
        || QCheck.Test.fail_reportf(
             "negative_number_keeps_its_minus, %s: %s",
             name,
             {
               let (exp, _, pat) = negative_terms(n);
               print_seg(
                 print(with_number(program, ~at, ~use, ~exp, ~pat)),
               );
             },
           )
      );
    },
  );
};

/* The programs of the two laws below, and what they look at. */

/* A program's `module M<n>`s renamed `m<n>`: a module may have a lowercase
   name, and only its binder says that it is a module. */
let lowercase_modules = (program: string): string =>
  Str.global_replace(Str.regexp("\\bM\\([0-9]+\\)"), "m\\1", program);

/* A drawn program, put in a lowercase module, so that each case has one to
   look at: with or without a signature, and with the drawn modules' names in
   lowercase or not. */
let arb_module_program: QCheck.arbitrary(string) =
  QCheck.make(
    ~print=Fn.id,
    QCheck.Gen.(
      map3(
        (lower, signature, program) =>
          "module m0 "
          ++ (signature ? ": { let w : Int } " : "")
          ++ "= {\nlet w = "
          ++ (lower ? lowercase_modules(program) : program)
          ++ "\n} in\nm0.w",
        bool,
        bool,
        QCheck_Util.gen_program(~stuck=false),
      )
    ),
  );

/* What stands after the dot: half the time a leaf, as a name is where the
   parentheses matter most and a compound term is seldom one. */
let arb_projected: QCheck.arbitrary(Exp.t) =
  QCheck.oneof([
    QCheck_Util.arb_exp_full(~fuel=0, ~size=0, ()),
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
  ])
  |> QCheck.map(QCheck_Util.for_printing);

/* The names that the text binds with `module`. */
let module_names = (text: string): list(string) =>
  String.split_on_chars(text, ~on=[' ', '\n', '(', ')', ';'])
  |> List.fold(~init=(false, []), ~f=((after, names), word) =>
       (String.equal(word, "module"), after ? [word, ...names] : names)
     )
  |> snd;

/* The names of [names] that [e] binds with a `let`. */
let let_bound_modules = (names: list(string), e: Exp.t): list(string) => {
  let found = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | Let(p, _, _) =>
            found :=
              List.filter(Pat.bound_vars(p), ~f=x =>
                List.mem(names, x, ~equal=String.equal)
              )
              @ found^
          | _ => ()
          };
          continue(e);
        },
      e,
    );
  found^;
};

/* What a result and the steps of a program show, printed: after elaboration,
   after each of the first six steps, and the body of a function that was
   evaluated. */
let shown_while_running = (text: string): list(string) => {
  let elaborated = src => Test_Evaluator_Prelude.(elaborate(parse_exp(src)));
  let program = elaborated(text);
  let rec steps = (n, e) =>
    switch (n > 0 ? Test_Evaluator_Prelude.single_step(e) : None) {
    | Some(next) => [next, ...steps(n - 1, next)]
    | None => []
    };
  let function_ =
    Test_Evaluator_Prelude.(
      evaluate(elaborated("fun unused -> (" ++ text ++ ")"))
    );
  let settings =
    ExpToSegment.Settings.of_core(
      ~inline=true,
      ~fold_fn_bodies=`NoFold,
      CoreSettings.on,
    );
  List.map([program, function_, ...steps(6, program)], ~f=e =>
    print_seg(
      ExpToSegment.exp_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings,
        e,
      ),
    )
  );
};

let print_editable = (e: Exp.t): string =>
  print_seg(
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=ExpToSegment.Settings.editable(~inline=true),
      e,
    ),
  );
let read_back = (text: string): option(Exp.t) =>
  Parser.to_term(text, ~root=Exp);
/* `t.` with [rhs] where a label goes. */
let projection = (rhs: Exp.t): Exp.t =>
  IdTagged.FreshGrammar.(
    Exp.dot(Exp.var("t"), Label.multi_hole([Exp(rhs)]))
  );

/* Printed and read back, no state of a running program binds with `let` a name
   that its text binds with `module`. */
let a_module_stays_a_module = (text: string): bool => {
  let names = module_names(text);
  List.for_all(shown_while_running(text), ~f=shown =>
    List.is_empty(let_bound_modules(names, AtOnce.written_exp(shown)))
  );
};

/* `t.(e)`, printed with its parentheses or after a step has taken them away,
   reads back as `t.(e)`, not as a field name, and prints the same again. */
let a_computed_projection_stays_computed = (e: Exp.t): bool => {
  let expected = projection(IdTagged.FreshGrammar.Exp.parens(e));
  List.for_all(
    [expected, projection(e)],
    ~f=term => {
      let printed = print_editable(term);
      Option.exists(read_back(printed), ~f=read =>
        Test_Menhir.same_term(expected, read)
        && String.equal(print_editable(read), printed)
      );
    },
  );
};

let shown_binding_tests = (
  "ExpToSegment: Module bindings and computed projections",
  List.concat([
    QuickAndSlow.law(
      ~quick=1,
      ~count=40,
      "a module stays a module",
      arb_module_program,
      a_module_stays_a_module,
    ),
    QuickAndSlow.law(
      ~quick=8,
      ~count=500,
      "a computed projection stays computed",
      arb_projected,
      a_computed_projection_stays_computed,
    ),
  ]),
);

/* Give generated holes the lexemes that MakeTerm records for an explicit `?`
   and an unknown binary operator `w`, so random programs exercise lexeme
   preservation through evaluation and stepping. */
let stamp_hole_lexemes = (exp: Language.Exp.t): Language.Exp.t =>
  Language.Exp.map_term(
    ~f_exp=
      (continue, e: Language.Exp.t) =>
        switch (e.term) {
        | EmptyHole => with_hole_lexeme("?", e)
        | MultiHole([Exp(_), Exp(_)]) => with_hole_lexeme("w", continue(e))
        /* Any other form keeps its annotation as generated; walk its children. */
        | _ => continue(e)
        },
    exp,
  );

/* Most terms come straight from the full generator. Also draw steps that
   return an explicit hole or a stuck operator, even with a small budget. */
let stepper_lexeme_cases = {
  module E = IdTagged.FreshGrammar.Exp;
  let draw = ((form, e)) => {
    let exp =
      switch (form) {
      | `Any => e
      | `Hole => E.let_(IdTagged.FreshGrammar.Pat.wild(), e, E.empty_hole())
      | `Operator => E.parens(E.multi_hole([Exp(e), Exp(E.int(0))]))
      };
    stamp_hole_lexemes(exp);
  };
  QCheck.pair(
    QCheck.oneof_list([`Any, `Any, `Any, `Any, `Hole, `Operator]),
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
  )
  |> QCheck.map(draw)
  |> QCheck.set_print(QCheck_Util.show_core_exp);
};

let print_with_distinct_holes = e =>
  Printer.of_segment(~holes="_", exp_to_segment(e));

/* If both reductions reach the same term, they must print the same holes. */
let stepper_result_prints_as_evaluator = (evaluated, stepped) => {
  let eval_s = print_with_distinct_holes(evaluated);
  let step_s = print_with_distinct_holes(stepped);
  String.equal(eval_s, step_s)
  || QCheck.Test.fail_reportf(
       "[stepper_result_prints_as_evaluator] evaluator printed %S, stepper printed %S",
       eval_s,
       step_s,
     );
};

/* Count only expression holes. A question mark in a type or a string
   does not exercise this part of the printer. */
let has_hole_lexeme = (lexeme, e) =>
  Option.is_some(
    Exp.find_subterm(
      ~f=
        node =>
          switch (node.term, node.annotation.lexeme) {
          | (EmptyHole, Some("?")) => String.equal(lexeme, "?")
          | (MultiHole(_), Some("w")) => String.equal(lexeme, "w")
          /* All other nodes lack the hole spellings we draw. */
          | _ => false
          },
      e,
    ),
  );

/* Substitution into a stuck operation must print the written operator
   followed by the value, including the original spelling of a hole. */
let exposes_written_operand = ((op, spelling, left)) => {
  module E = IdTagged.FreshGrammar.Exp;
  open Test_Evaluator_Prelude;
  let body =
    E.multi_hole([Exp(left), Exp(E.var("x"))]) |> with_hole_lexeme(op);
  let (rhs, value) =
    switch (spelling) {
    | Some(token) => (with_hole_lexeme(token, E.empty_hole()), token)
    | None => (E.bin_op(Int(Plus), E.int(1), E.int(1)), "2")
    };
  let program = E.let_(IdTagged.FreshGrammar.Pat.var("x"), rhs, body);
  let expected = " " ++ op ++ " " ++ value;
  let shows = (who, result) => {
    let text = print_with_distinct_holes(result);
    String.is_suffix(text, ~suffix=expected)
    || QCheck.Test.fail_reportf(
         "[exposes_written_operand] %s printed %S, expected suffix %S",
         who,
         text,
         expected,
       );
  };
  let e = elaborate(program);
  switch (full_small_step_reduction(~step_limit=8, e)) {
  | StepLimitExceeded =>
    QCheck.Test.fail_report("[exposes_written_operand] did not finish")
  | LimitedCompleted((stepped, _)) =>
    shows("stepper", stepped) && shows("evaluator", evaluate(e))
  };
};

let stepper_lexeme_tests = {
  let compared = QuickAndSlow.aim(~minimum=380, "programs compared");
  let with_hole = QuickAndSlow.aim(~minimum=20, "results with an explicit ?");
  let with_operator =
    QuickAndSlow.aim(~minimum=20, "results with an unknown operator");
  let evaluator_limit =
    QuickAndSlow.aim("only evaluator ran out of operations");
  let stepper_limit = QuickAndSlow.aim("only stepper ran out of steps");
  let both_limits = QuickAndSlow.aim("both reached their limits");
  let different = QuickAndSlow.aim("different terms");
  let skip = aim => {
    QuickAndSlow.reach(aim);
    true;
  };
  let compare_results =
      (evaluated: Evaluator.limited_result, stepped: Evaluator.limited_result) =>
    switch (evaluated, stepped) {
    /* Neither reduction has a final term to print. */
    | (StepLimitExceeded, StepLimitExceeded) => skip(both_limits)
    /* An evaluator operation is only part of a step. No evaluator result. */
    | (StepLimitExceeded, LimitedCompleted(_)) => skip(evaluator_limit)
    /* The stepper used its own budget. No final step to print. */
    | (LimitedCompleted(_), StepLimitExceeded) => skip(stepper_limit)
    | (LimitedCompleted((evaluated, _)), LimitedCompleted((stepped, _))) =>
      if (Exp.fast_equal(stepped, evaluated)) {
        QuickAndSlow.reach(compared);
        if (has_hole_lexeme("?", evaluated)) {
          QuickAndSlow.reach(with_hole);
        };
        if (has_hole_lexeme("w", evaluated)) {
          QuickAndSlow.reach(with_operator);
        };
        stepper_result_prints_as_evaluator(evaluated, stepped);
      } else {
        /* Different syntax can print differently even when the results agree
           up to residual casts and renaming. Check that agreement as in
           Test_Evaluator_Properties.stepper_law. */
        QuickAndSlow.reach(different);
        Test_Evaluator_Properties.check_same_result(stepped, evaluated);
        true;
      }
    };
  (
    "ExpToSegment: Stepper lexemes",
    QuickAndSlow.law(
      ~quick=6,
      ~count=500,
      "The written operator precedes the substituted value or hole",
      QCheck.triple(
        QCheck.oneof_list(["w", "@@@"]),
        QCheck.oneof_list([
          Some(Token.explicit_hole),
          Some(Token.ellipsis),
          None,
        ]),
        QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
      ),
      exposes_written_operand,
    )
    @ [
      /* A hole stepped as a whole keeps its unknown operator. Nothing inside
         the hole steps, so each program needs a step whose result is the hole. */
      test_case("A step to a hole keeps its operator", `Quick, () =>
        List.iter(
          ~f=
            src => {
              let rec go = (n, e) => {
                let text = print_seg(exp_to_segment(e));
                check(
                  bool,
                  text,
                  true,
                  String.is_substring(text, ~substring=" w"),
                );
                switch (Test_Evaluator_Prelude.single_step(e)) {
                | Some(_) when n >= 9 => fail(src ++ ": step limit exceeded")
                | Some(e) => go(n + 1, e)
                | None => n
                };
              };
              let steps =
                go(0, Test_Evaluator_Prelude.(elaborate(parse_exp(src))));
              check(bool, src ++ ": takes a step", true, steps > 0);
            },
          [
            "(0 w (1 + 1))",
            "(0 w (1 >=. 2.))(3)",
            "((0 w (1 >=. 2.))(use 1 in 2))",
          ],
        )
      ),
      /* The evaluator keeps lexemes, so the stepper must keep the same ones:
         an unknown operator, and an explicit `?` (other holes print as `_`
         here, to tell them apart). */
      test_case("The stepper's result prints as the evaluator's", `Quick, () =>
        List.iter(
          ~f=
            ((lexeme, src)) => {
              open Test_Evaluator_Prelude;
              let e = elaborate(parse_exp(src));
              let expected = evaluate(e);
              check(bool, src, true, has_hole_lexeme(lexeme, expected));
              switch (full_small_step_reduction(e)) {
              | StepLimitExceeded => fail(src ++ ": did not finish")
              | LimitedCompleted((stepped, _)) =>
                check(
                  string,
                  src,
                  print_with_distinct_holes(expected),
                  print_with_distinct_holes(stepped),
                )
              };
            },
          [
            ("?", "let x = ? in x"),
            ("?", "(?)"),
            ("w", "(fun x -> x w 2)(1 + 1)"),
            ("w", "1; (2 w 3)"),
          ],
        )
      ),
      ...QuickAndSlow.law(
           ~quick=12,
           /* One stream keeps the full set of draws independent of the quick budget. */
           ~parts=1,
           ~count=400,
           ~aims=[
             compared,
             with_hole,
             with_operator,
             evaluator_limit,
             stepper_limit,
             both_limits,
             different,
           ],
           "Stepping keeps the same hole and operator lexemes as evaluation",
           stepper_lexeme_cases,
           exp => {
             open Test_Evaluator_Prelude;
             let e = elaborate(exp);
             compare_results(
               Language.Evaluator.evaluate_and_limit(
                 ~step_limit=2000,
                 ~env=Language.Builtins.env_init,
                 e,
               ),
               full_small_step_reduction(
                 ~step_limit=200,
                 Language.Substitution.in_exp(Language.Builtins.env_init, e),
               ),
             );
           },
         ),
    ],
  );
};

let all = [
  shown_binding_tests,
  ("Round-Trip: Negative values", negative_numbers),
  hole_operator_tests,
  stranded_type_tests,
  incomplete_layout_tests,
  Enclosed.tests,
  (
    "ExpToSegment: Defensive printing",
    QuickAndSlow.law(
      ~quick=5,
      ~count=50,
      "Printing an annotated binder twice adds no parentheses",
      QCheck.pair(
        QCheck.oneof_list([
          ("fun x : ", " -> x"),
          ("let x : ", " = 1 in 2"),
          ("module M : ", " = 1 in 2"),
        ]),
        QCheck.oneof_list([
          "Int",
          "(Int)",
          "[Int]",
          "(Int -> Int)",
          "(Int, Bool)",
          "(a=Int)",
        ]),
      ),
      (((binder, body), typ)) => {
        let src = binder ++ typ ++ body;
        let print = s =>
          Parser.to_term(s, ~root=Exp)
          |> Option.value_exn
          |> exp_to_segment
          |> print_seg;
        let once = print(src);
        let twice = print(once);
        String.equal(once, twice)
        || QCheck.Test.fail_reportf(
             "%s printed as %s then %s",
             src,
             once,
             twice,
           );
      },
    ),
  ),
  float_text_tests,
  spacing_tests,
  idempotence_tests,
  operator_hole_operand_tests,
  renamed_binder_tests,
  folded_function_tests,
  tests,
  pad_ids_tests,
  roundtrip_tests,
  roundtrip_incomplete_tests,
  roundtrip_defensive_paren_tests,
  roundtrip_larger_programs,
  roundtrip_grout_string_tests,
  roundtrip_projector_tests,
  defensive_paren_tests,
  hidden_fixpoint_tests,
  evaluated_binding_tests,
  stepper_lexeme_tests,
  property_tests,
];
