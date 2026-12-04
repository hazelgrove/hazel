/**
 * This file contains tests to validate the `MakeTerm` module's ability to convert
 * zippers into expressions.
 */
open Alcotest;
module Fresh = Language.IdTagged.FreshGrammar;
let exp_typ =
  testable(
    Fmt.using(Language.Exp.show, Fmt.string),
    Language.Exp.fast_equal,
  );

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};
let exp_check = (expected, actual) =>
  check(exp_typ, actual, expected, parse_exp(actual));

let tests =
  Fresh.(
    "MakeTerm",
    Exp.[
      test_case("Integer Literal", `Quick, () => exp_check(int(0), "0")),
      /* Text over 100 characters is parsed in pieces split at whitespace; a
         split must not separate a type's `...` from its operand. */
      test_case("A long ascription parses as a short one does", `Quick, () =>
        List.iter(
          ~f=
            n => {
              let text = String.make(n, 'y') ++ " : (a=Int) ... B";
              exp_check(parens(parse_exp(text)), "(" ++ text ++ ")");
            },
          List.range(80, 101),
        )
      ),
      test_case("Float literal", `Quick, () =>
        exp_check(float(2.000000), "2.000000")
      ),
      test_case("Empty Hole", `Quick, () => exp_check(empty_hole(), "?")),
      /* A token no sort reads ends no run: the items around it keep an
       * expression's sorts, and `;` inside parens stays a sequence. */
      test_case(
        "Unknown token starts a module item: applied to a type", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_exp(int(1)),
            Mod.mod_exp(parse_exp({|^w^ @< (^_^) >|})),
            Mod.mod_exp(int(2)),
          ]),
          {|{ 1; ^w^ @< (^_^) >; 2 }|},
        )
      ),
      test_case("Parenthesized sequence as a module item", `Quick, () =>
        exp_check(
          module_([Mod.mod_exp(parse_exp({|(9; 8)|}))]),
          {|{ (9; 8) }|},
        )
      ),
      test_case("Free Variable", `Quick, () => exp_check(var("x"), "x")),
      test_case("Parenthesized Expression", `Quick, () =>
        exp_check(parens(int(0)), "(0)")
      ),
      /* An unknown token's item is an expression, so a `:` after it is an
       * ascription. */
      test_case("Unknown token starts a module item: ascribed", `Quick, () =>
        exp_check(
          module_([Mod.mod_exp(parse_exp({|^w^:(^_^)|}))]),
          {|{ ^w^:(^_^) }|},
        )
      ),
      test_case("Floating operation", `Quick, () =>
        exp_check(bin_op(Float(Plus), float(1.0), float(2.0)), "1. +. 2.")
      ),
      test_case("Let Expression", `Quick, () =>
        exp_check(let_(Pat.var("x"), int(1), var("x")), "let x = 1 in x")
      ),
      /* `case`'s `| =>` molds as an expression's inside `{ }`. */
      test_case("Case as a module item", `Quick, () =>
        exp_check(
          module_([Mod.mod_exp(parse_exp({|case _ | _ => 1 end|}))]),
          {|{ case _ | _ => 1 end }|},
        )
      ),
      test_case("Function Application", `Quick, () =>
        exp_check(ap(Forward, var("f"), var("x")), "f(x)")
      ),
      test_case("Named Function Definition", `Quick, () =>
        exp_check(
          let_(
            Pat.var("f"),
            fn(Pat.var("x"), var("x"), None, None), // It seems as though the function naming happens during elaboration and not during parsing
            int(1),
          ),
          "let f = fun x -> x in 1",
        )
      ),
      test_case("Incomplete Function Definition", `Quick, () =>
        exp_check(
          let_(
            Pat.empty_hole(),
            fn(Pat.var("x"), empty_hole(), None, None),
            empty_hole(),
          ),
          "let    = fun x ->   in  ",
        )
      ),
      test_case("Constructor", `Quick, () =>
        exp_check(constructor("A", None), "A")
      ),
      test_case("Type Alias", `Quick, () =>
        exp_check(
          ty_alias(TPat.var("x"), Typ.int(), int(1)),
          "type x = Int in 1",
        )
      ),
      test_case(
        "Duplicate constructors in type alias don't become bad entries",
        `Quick,
        ()
        // turning them into bad entries led to this regression
        // https://github.com/hazelgrove/hazel/issues/1458
        =>
          exp_check(
            ty_alias(
              TPat.var("A2"),
              Typ.(
                sum([
                  Variant(
                    "A",
                    Language.ConstructorMap.mk_variant_ann(
                      ~ids=[Util.Id.mk()],
                      (),
                    ),
                    None,
                  ),
                  Variant(
                    "A",
                    Language.ConstructorMap.mk_variant_ann(
                      ~ids=[Util.Id.mk()],
                      (),
                    ),
                    None,
                  ),
                ])
              ),
              empty_hole(),
            ),
            "type A2 = A + A in ?",
          )
        ),
      test_case("Singleton Labeled Tuple ascription in let", `Quick, () =>
        exp_check(
          let_(
            Pat.asc(
              Pat.var("x"),
              Typ.(parens(prod([tup_label(label("l"), string())]))),
            ),
            parens(string("a")),
            var("x"),
          ),
          "let x : (l=String) = (\"a\") in x",
        )
      ),
      test_case("Assigning labeled tuple to variable", `Quick, () =>
        exp_check(
          let_(
            Pat.var("x"),
            parens(tuple([tup_label(label("l"), int(32))])),
            let_(
              Pat.(
                asc(
                  var("y"),
                  Typ.(parens(prod([tup_label(label("l"), int())]))),
                )
              ),
              var("x"),
              var("y"),
            ),
          ),
          "let x = (l=32) in
             let y : (l=Int) = x in y",
        )
      ),
      test_case("Multiple labels tuple", `Quick, () =>
        exp_check(
          parens(
            tuple([
              tup_label(label("l"), int(32)),
              tup_label(label("l2"), string("")),
            ]),
          ),
          {|(l=32, l2="")|},
        )
      ),
      test_case("Multiple labels in let tuple", `Quick, () =>
        exp_check(
          let_(
            Pat.(
              asc(
                var("x"),
                Typ.(
                  parens(
                    prod([
                      tup_label(label("l"), int()),
                      tup_label(label("l2"), string()),
                    ]),
                  )
                ),
              )
            ),
            parens(
              tuple([
                tup_label(label("l"), int(32)),
                tup_label(label("l2"), string("")),
              ]),
            ),
            var("x"),
          ),
          {|let x : (l=Int, l2=String) = (l=32, l2="") in x|},
        )
      ),
      test_case("Unparenthesized labeled tuple element in list", `Quick, () => {
        exp_check(
          list_lit([tuple([tup_label(label("l"), int(32))]), int(1)]),
          {|[l=32, 1]|},
        )
      }),
      test_case("Malformed label in singleton tuple", `Quick, () =>
        exp_check(
          parens(tuple([tup_label(multi_hole([Exp(int(1))]), int(3))])),
          "(1=3)",
        )
      ),
      test_case("Quoted label in tuple", `Quick, () =>
        exp_check(tuple([tup_label(label("a"), int(3))]), "(`a`=3)")
      ),
      test_case("Quoted label in projection", `Quick, () =>
        exp_check(dot(empty_hole(), label("a")), "?.`a`")
      ),
      test_case(
        "Quoted label with non-alpha characters",
        `Quick,
        () => {
          exp_check(dot(empty_hole(), label("a-b_c")), "?.`a-b_c`");
          exp_check(
            tuple([
              tup_label(label(" "), int(1)),
              tup_label(label(""), int(2)),
            ]),
            "(` `=1, ``=2)",
          );
          exp_check(
            tuple([tup_label(label("multi word label"), int(1))]),
            "(`multi word label`=1)",
          );
        },
      ),
      test_case(
        "Tuple extension and function application precedence", `Quick, () =>
        exp_check(
          tuple_extension(
            tuple([]),
            ap(Forward, var("from_lvs"), list_lit([])),
          ),
          {|() ... from_lvs([])|},
        )
      ),
      test_case("Quoted label in pattern", `Quick, () =>
        exp_check(
          fn(
            Pat.(tuple([tup_label(label("a"), empty_hole())])),
            empty_hole(),
            None,
            None,
          ),
          {|fun (`a`=?) -> ?|},
        )
      ),
      test_case("Quoted label in type", `Quick, () =>
        exp_check(
          ty_alias(
            TPat.var("t"),
            Typ.(prod([tup_label(label("a"), Typ.int())])),
            empty_hole(),
          ),
          {|type t = (`a`=Int) in ?|},
        )
      ),
      test_case("Dot projection with Quoted label", `Quick, () =>
        exp_check(dot(empty_hole(), label("a")), "? . `a`")
      ),
      test_case("Scientific notation floating point", `Quick, () =>
        exp_check(float(1.2e30), "1.2e30")
      ),
      test_case("group_by_label flips variable to label sort", `Quick, () => {
        exp_check(
          ap(
            Forward,
            var("group_by_label"),
            tuple([label("l"), list_lit([])]),
          ),
          {|group_by_label(`l`,  [])|},
        )
      }),
      test_case("Livelit name parsing", `Quick, () =>
        exp_check(livelit_name("slider"), "^slider")
      ),
      test_case("Livelit ap parsing", `Quick, () =>
        exp_check(
          ap(Forward, livelit_name("slider"), int(50)),
          "^slider(50)",
        )
      ),
      test_case("Product extension in ascription", `Quick, () =>
        exp_check(
          asc(
            empty_hole(),
            Typ.(
              prod_extension(
                prod([tup_label(label("a"), int()), string()]),
                prod([
                  tup_label(label("b"), int()),
                  tup_label(label("c"), float()),
                ]),
              )
            ),
          ),
          "? : (a=Int, String) ... (b=Int, c=Float)",
        )
      ),
      test_case("Singleton unlabeled tuple", `Quick, () =>
        exp_check(
          tuple([tup_label(explicit_non_label(), int(1))]),
          "(_ = 1)",
        )
      ),
      test_case("Multiple unlabeled tuple entries", `Quick, () =>
        exp_check(
          tuple([
            tup_label(explicit_non_label(), int(1)),
            tup_label(explicit_non_label(), int(2)),
            tup_label(explicit_non_label(), int(3)),
          ]),
          "(_ = 1, _ = 2, _ = 3)",
        )
      ),
      test_case("Explicit unlabeled in type", `Quick, () =>
        exp_check(
          asc(
            empty_hole(),
            Typ.(prod([tup_label(explicit_non_label(), int())])),
          ),
          "? : (_=Int)",
        )
      ),
      test_case("Explicit unlabeled in pattern", `Quick, () =>
        exp_check(
          let_(
            Pat.(tuple([tup_label(explicit_non_label(), var("x"))])),
            tuple([tup_label(explicit_non_label(), int(1))]),
            var("x"),
          ),
          {|let (_=x) = (_=1) in x|},
        )
      ),
      /* Module parsing tests */
      test_case("Empty module", `Quick, () =>
        exp_check(module_([]), {|{}|})
      ),
      test_case("Module with single let binding", `Quick, () =>
        exp_check(
          module_([Mod.mod_let(Pat.var("x"), int(1))]),
          {|{ let x = 1 }|},
        )
      ),
      test_case("Module with multiple bindings", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_let(Pat.var("x"), int(1)),
            Mod.mod_let(Pat.var("y"), int(2)),
          ]),
          {|{ let x = 1; let y = 2 }|},
        )
      ),
      test_case("Module with type alias", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_type(TPat.var("T"), Typ.int()),
            Mod.mod_let(Pat.var("x"), int(1)),
          ]),
          {|{ type T = Int; let x = 1 }|},
        )
      ),
      test_case("Module dot access", `Quick, () =>
        exp_check(
          dot(module_([Mod.mod_let(Pat.var("x"), int(1))]), label("x")),
          {|{ let x = 1 }.x|},
        )
      ),
      test_case("Nested module", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_let(
              Pat.var("m"),
              module_([Mod.mod_let(Pat.var("y"), int(1))]),
            ),
          ]),
          {|{ let m = { let y = 1 } }|},
        )
      ),
      /* Note: M.x parses as Dot(Constructor("M"), Label("x")) because
         MakeTerm produces Constructor for capitalized names in expression
         position. The capitalized-to-Var fallback happens during statics. */
      test_case("Module keyword", `Quick, () =>
        exp_check(
          module_exp(
            MPat.var("M"),
            module_([Mod.mod_let(Pat.var("x"), int(1))]),
            dot(constructor("M", None), label("x")),
          ),
          {|module M = { let x = 1 } in M.x|},
        )
      ),
      test_case("Module keyword lowercase", `Quick, () =>
        exp_check(
          module_exp(
            MPat.var("m"),
            module_([Mod.mod_let(Pat.var("x"), int(1))]),
            dot(var("m"), label("x")),
          ),
          {|module m = { let x = 1 } in m.x|},
        )
      ),
      test_case("Module with bare expression", `Quick, () =>
        exp_check(module_([Mod.mod_exp(int(42))]), {|{ 42 }|})
      ),
      /* Regression: parenthesizing a grout-rooted segment classifies the
       * paren tile at Sort.Any, which used to derive an op(Any, []) mold
       * (one child, empty in_) — List.nth raised in Segment.remold_tile
       * and MakeTerm's tile kids. */
      test_case(
        "Parenthesize grout-rooted segment",
        `Quick,
        () => {
          let seg = [Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex)];
          let wrapped = [Haz3lcore.Segment.parenthesize(seg)];
          let _ = Haz3lcore.Segment.remold(wrapped, Haz3lcore.Sort.Exp);
          let _ = Haz3lcore.MakeTerm.go(wrapped);
          ();
        },
      ),
      /* A one-argument application or `()` that falls back to a hole keeps
         its parens as a node of its own, which must not share the hole's
         id. */
      test_case("A hole's parens kid has its own id", `Quick, () =>
        List.iter(
          ~f=
            (s: string) => {
              let ids = ref([]);
              let _ =
                Language.Grammar.map_exp_annotation(
                  (a: Language.IdTagged.IdTag.t) => {
                    ids := a.ids @ ids^;
                    a;
                  },
                  parse_exp(s),
                );
              check(
                Alcotest.int,
                "ids shared between nodes in " ++ s,
                0,
                List.length(ids^)
                - List.length(
                    List.dedup_and_sort(~compare=Language.Id.compare, ids^),
                  ),
              );
            },
          ["x:a b(c) + 1", "x:a b() + 1"],
        )
      ),
      /* An unknown operator joining a module item's operands stays one
         item, an expression holding the operator, so it prints. */
      test_case(
        "Unknown operator in a module item",
        `Quick,
        () => {
          let one_item = (e: Language.Exp.t) =>
            switch (e.term) {
            | Module([{term: ModExp(_), _}]) => ()
            | _ =>
              Alcotest.fail(
                "expected one expression item: " ++ Language.Exp.show(e),
              )
            };
          let e = parse_exp("{ x !!! y }");
          one_item(e);
          let printed =
            Haz3lcore.(
              ExpToSegment.exp_to_segment(
                ~settings=ExpToSegment.Settings.editable(~inline=true),
                e,
              )
              |> Printer.of_segment(~holes="?", _)
            );
          check(Alcotest.string, "printed", "{ x !!! y }", printed);
          one_item(parse_exp(printed));
        },
      ),
      ...List.map(
           ~f=
             (tok: string) =>
               test_case(
                 "Invalid token: " ++ tok,
                 `Quick,
                 () => {
                   exp_check(invalid(tok), tok);
                   /* Term → text → term keeps the same invalid payload. */
                   let printed =
                     Haz3lcore.(
                       ExpToSegment.exp_to_segment(
                         ~settings=
                           ExpToSegment.Settings.editable(~inline=true),
                         invalid(tok),
                       )
                       |> Printer.of_segment(~holes="?", _)
                     );
                   exp_check(invalid(tok), printed);
                 },
               ),
           MenhirParser.AST.invalid_token_examples,
         ),
    ],
  );

/* Reading text with errors in it: what the editor and the CLI make of it,
   with nothing printed (or the print only checked for crashing). */
module InvalidText = {
  open Haz3lcore;
  open Language;
  open ReadBack;

  let tests = (
    "MakeTerm: invalid text",
    [
      /* Typed text the parser completes into a paren around a case rule. */
      test_case("An unclosed paren before a case rule reads", `Quick, () =>
        List.iter(
          ["case x ( | a => 1 end", "case x (\n| a => 1 end"], ~f=text =>
          check(
            bool,
            "read " ++ text,
            true,
            Option.is_some(Typed.read(text)),
          )
        )
      ),
      /* Completing a rule's `=>` turns the gap after its pattern from a
         juxtaposition into the rule's body: the grout there changes shape, or
         the rules have no operand between them, which Skel.push_output can't
         handle. */
      test_case(
        "Unfinished case rules after an unclosed paren read", `Quick, () =>
        List.iter(
          ["case (\n| _\n| end", "case ( => 1\n| _\n| end"],
          ~f=text => {
            let term = Typed.read(text);
            check(bool, "read " ++ text, true, Option.is_some(term));
            let term = Option.value_exn(term);
            /* something is missing from each, so of printing only that it
               doesn't crash and that a reprint reads is checked */
            check(bool, "incomplete " ++ text, true, is_incomplete(term));
            check(bool, "prints " ++ text, true, print_reads_back(term));
          },
        )
      ),
      /* A word that starts a keyword (`th` of `then`) is no operator of an
         expression: after an ascription's type it joins what is around it
         at the type's sort, so what follows it is read as a type. */
      test_case("A keyword's prefix after an ascription's type", `Quick, () =>
        check(
          bool,
          "what follows `th` in 1 : Int th x is a type",
          true,
          switch (Option.value_exn(Typed.read("1 : Int th x")).term) {
          | MultiHole([_, Typ(_)]) => true
          | _ => false
          },
        )
      ),
      /* An unknown operator after a declaration's name joins the name to
         what follows it, so the declaration is of a hole and `a` is not
         declared, where a space leaves `let a` an item of its own. */
      test_case(
        "An unknown operator after a declaration's name",
        `Quick,
        () => {
          let items = (text: string): list(Sig.term) =>
            switch (Option.value_exn(Typed.read(text)).term) {
            | Asc(_, {term: Sig(items), _}) =>
              List.map(items, ~f=(item: Sig.t) => item.term)
            | _ => []
            };
          check(
            bool,
            "joined by an operator",
            true,
            switch (items("1 : { let a !!! let b }")) {
            | [SigLet({term: MultiHole(_), _})] => true
            | _ => false
            },
          );
          check(
            bool,
            "joined by a space",
            true,
            switch (items("1 : { let a let b }")) {
            | [SigLet({term: Var("a"), _}), MultiHole(_)] => true
            | _ => false
            },
          );
        },
      ),
      /* A signature that is one hole (an operator's, or an expression's form
         stranded there) keeps that hole's ids for the hole: the ids a
         signature takes from its body are its `;`s. */
      test_case("A one-hole signature shares no id with its hole", `Quick, () =>
        List.iter(
          [
            "1 : { x !!! y }",
            "1 : { if a then b else c }",
            "1 : { let a !!! let b }",
          ],
          ~f=text => {
            let term = Option.value_exn(Typed.read(text));
            let of_sigs = ref([]);
            let of_others = ref([]);
            let other = (continue, x) => {
              of_others := IdTagged.ids(x) @ of_others^;
              continue(x);
            };
            let _ =
              Exp.map_term(
                ~f_typ=
                  (continue, t) => {
                    switch (t.term) {
                    | Sig(_) => of_sigs := IdTagged.ids(t) @ of_sigs^
                    | _ => of_others := IdTagged.ids(t) @ of_others^
                    };
                    continue(t);
                  },
                ~f_exp=other,
                ~f_pat=other,
                ~f_sig=other,
                term,
              );
            check(
              bool,
              "a signature in " ++ text,
              false,
              List.is_empty(of_sigs^),
            );
            check(
              bool,
              text,
              false,
              List.exists(of_sigs^, ~f=id =>
                List.mem(of_others^, id, ~equal=Id.equal)
              ),
            );
          },
        )
      ),
      /* TODO(#2856): read the hole back whole, not paired with the `let`. */
      test_case(
        "A keyword joining a hole pairs with an enclosing form", `Quick, () =>
        check(
          bool,
          "the hole reads back whole",
          false,
          !
            is_incomplete(
              Option.value_exn(Typed.read("let _ = (1 in 2) in 3")),
            ),
        )
      ),
      /* The parser splits long text into pieces parsed separately; `...`
         after the 100th character still extends the ascribed type. */
      test_case("Long ascribed type with an extension", `Quick, () =>
        check(
          bool,
          "parses as an ascription",
          true,
          switch (
            Parser.to_term(
              "x:("
              ++ String.concat(~sep=" + ", List.init(14, ~f=_ => "Bool"))
              ++ ") ... B",
              ~root=Exp,
            )
          ) {
          | Some({term: Asc(_), _}) => true
          | _ => false
          },
        )
      ),
    ],
  );
};

let invalid_text_tests = InvalidText.tests;
