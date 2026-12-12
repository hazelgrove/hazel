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

/* Parse [seg] twice: every output, ids included, must agree. Terms the
   parse builds itself get ids derived from the pieces they wrap. */
let segment_parses_agree = (~masks=?, seg: Haz3lcore.Segment.t) => {
  let a = Haz3lcore.MakeTerm.go_impl(~masks?, seg);
  let b = Haz3lcore.MakeTerm.go_impl(~masks?, seg);
  check(bool, "term", true, Poly.equal(a.term, b.term));
  check(bool, "terms", true, Poly.equal(a.terms, b.terms));
  check(bool, "term_data", true, Poly.equal(a.term_data, b.term_data));
  check(bool, "projectors", true, Poly.equal(a.projectors, b.projectors));
  check(
    bool,
    "projector_list",
    true,
    Poly.equal(a.projector_list, b.projector_list),
  );
};

let parses_agree = (s: string) =>
  Haz3lcore.Parser.to_segment(~root=Exp, s)
  |> Option.value_exn(~message="Failed to parse: " ++ s)
  |> segment_parses_agree;

/* As [parses_agree], on the completed segment of a typed edit state:
   only edit states reach some cross-sort tiles */
let typed_parses_agree = (s: string) => {
  let seg =
    Haz3lcore.Zipper.unselect_and_zip(
      ~erase_buffer=true,
      Test_RoundtripFuzz.type_string(s),
    );
  let result =
    Haz3lcore.CanonicalCompletion.complete_segment_deep(
      ~sort=Haz3lcore.Sort.Exp,
      seg,
    );
  segment_parses_agree(
    ~masks=
      Haz3lcore.CanonicalCompletion.masks_of_records(result.shard_records),
    result.completed_seg,
  );
};

let tests =
  Fresh.(
    "MakeTerm",
    Exp.[
      test_case("Integer Literal", `Quick, () => exp_check(int(0), "0")),
      test_case("Float literal", `Quick, () =>
        exp_check(float(2.000000), "2.000000")
      ),
      test_case("Empty Hole", `Quick, () => exp_check(empty_hole(), "?")),
      test_case("Free Variable", `Quick, () => exp_check(var("x"), "x")),
      test_case("Parenthesized Expression", `Quick, () =>
        exp_check(parens(int(0)), "(0)")
      ),
      test_case("Floating operation", `Quick, () =>
        exp_check(bin_op(Float(Plus), float(1.0), float(2.0)), "1. +. 2.")
      ),
      test_case("Let Expression", `Quick, () =>
        exp_check(let_(Pat.var("x"), int(1), var("x")), "let x = 1 in x")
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
      test_case("Signature with module item", `Quick, () =>
        exp_check(
          let_(
            Pat.asc(
              Pat.var("m"),
              Typ.sig_([
                Sig.sig_module(
                  MPat.asc(
                    MPat.var("Inner"),
                    Typ.sig_([
                      Sig.sig_let(Pat.asc(Pat.var("x"), Typ.int())),
                    ]),
                  ),
                ),
              ]),
            ),
            module_([
              Mod.module_mod(
                MPat.var("Inner"),
                module_([Mod.mod_let(Pat.var("x"), int(1))]),
              ),
            ]),
            var("m"),
          ),
          {|let m : { module Inner : { let x : Int } } = { module Inner = { let x = 1 } } in m|},
        )
      ),
      test_case(
        "Signature of only a hole keeps the hole as an item", `Quick, () =>
        exp_check(
          let_(
            Pat.asc(Pat.var("m"), Typ.sig_([Sig.empty_hole()])),
            empty_hole(),
            var("m"),
          ),
          {|let m : { ? } = ? in m|},
        )
      ),
      test_case(
        "map_term reaches a nested signature's items",
        `Quick,
        () => {
          let int_to_bool = (continue, t: Language.Typ.t): Language.Typ.t =>
            switch (t.term) {
            | Atom(Int) => {
                ...t,
                term: Atom(Bool),
              }
            | _ => continue(t)
            };
          check(
            exp_typ,
            "Inner's `let x : Int` is retyped",
            parse_exp(
              {|let m : { module Inner : { let x : Bool } } = { module Inner = { let x = 1 } } in m|},
            ),
            Language.Exp.map_term(
              ~f_typ=int_to_bool,
              parse_exp(
                {|let m : { module Inner : { let x : Int } } = { module Inner = { let x = 1 } } in m|},
              ),
            ),
          );
        },
      ),
      /* a parse makes the ids of terms it builds itself (a singleton
         labeled tuple, a cross-sort hole, a pattern label's hole, a stray
         module or signature item) from the pieces they wrap */
      test_case("Two parses agree: a stray item in a signature", `Quick, () =>
        parses_agree({|let s : { let x : Int; (a=1) } = ? in s|})
      ),
      test_case("Two parses agree: a stray item in a module", `Quick, () =>
        parses_agree({|{ let x = 1; Int }|})
      ),
      test_case("Two parses agree: labeled tuples and holes", `Quick, () =>
        parses_agree(
          "let t = (a=1) in\nlet f = fun (b=x) -> x in\nlet g = fun (1=x) -> x in\nlet ty : (c=Int) = (c=2) in\nlet l : [(e=Int)] = [d=3] in\n(if ? then ? else ?)",
        )
      ),
      /* typ-side postfix parens on a non-type: [1] and the parens' kid
         each take a cross-sort hole */
      test_case("Two parses agree: a cross-sort hole", `Quick, () =>
        typed_parses_agree("?:1(")
      ),
      test_case("Two parses agree: a projector", `Quick, () =>
        parses_agree({|let b = ^^check(true) in (x=^^check(false))|})
      ),
    ],
  );
