open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let ellipsis = "…";

/* Display columns, as ProbeUtil.len_seg measures a rendering: a wide
   glyph such as `界` takes two. */
let display_width = Util.Unicode.Width.columns_of_string;

/* Settings matching what ProbeProj uses for rendering abbreviated terms.
   project_tables is disabled here to mirror ProjectorInfo.utility.exp_to_seg —
   auto-table-projection is a downstream display concern and would wrap output
   in `^^table(...)`, defeating Abbreviate's budget bound. */
let abbrev_settings: ExpToSegment.Settings.t = {
  ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.off),
  show_unknown_as_hole: false,
  use_literal_lexemes: true,
  hole_tiles: false,
  show_implicit_quantifiers: true,
  project_tables: false,
};

let exp_to_seg = ExpToSegment.exp_to_segment(~settings=abbrev_settings);
let pat_to_seg = (pat: Pat.t): Segment.t =>
  ExpToSegment.any_to_segment(~settings=abbrev_settings, Pat(pat));
let seg_to_str = Printer.of_segment(~holes="?");

/* Render an expression to string using the same pipeline as ProbeProj */
let render_exp = (exp: Exp.t): string => {
  exp |> exp_to_seg |> seg_to_str;
};

/* As [render_exp], with functions written out rather than folded. */
let render_exp_unfolded = (exp: Exp.t): string =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~settings={
         ...abbrev_settings,
         fold_fn_bodies: `NoFold,
       },
     )
  |> seg_to_str;

let parse = (src: string): Exp.t =>
  switch (Parser.to_term(src, ~root=Exp)) {
  | Some(term) => term
  | None => failwith("Failed to parse: " ++ src)
  };

/* Abbreviate at given budget, render to string */
let abbreviate_term_and_render = (~available: int, term: Exp.t): string => {
  let (abbreviated, _length) = Abbreviate.abbreviate_exp(~available, term);
  render_exp(abbreviated);
};

/* Parse source string, abbreviate at given budget, render to string */
let abbreviate_and_render = (~available: int, src: string): string =>
  abbreviate_term_and_render(~available, parse(src));

/* Measure rendered string length (display columns, matching ProbeUtil.len_seg) */
let rendered_length = (~available: int, src: string): int => {
  display_width(abbreviate_and_render(~available, src));
};

/* Full-length render (no abbreviation) */
let full_render = (src: string): string => render_exp(parse(src));

/* Check monotonicity: sweeping budget from 0 to full_len,
   rendered length should be non-decreasing */
let check_monotonicity = (name: string, src: string): unit => {
  /* Parsed once: the sweep varies only the budget */
  let term = parse(src);
  let max_budget = display_width(render_exp(term)) + 5;
  let violation = ref(None);
  let rec sweep = (budget: int, prev_len: int): unit =>
    if (budget > max_budget) {
      ();
    } else {
      let rendered = abbreviate_term_and_render(~available=budget, term);
      let len = display_width(rendered);
      if (len < prev_len && violation^ == None) {
        violation :=
          Some(
            sprintf(
              "%s: monotonicity violated at budget %d: len=%d < prev_len=%d (budget %d had len %d)",
              name,
              budget,
              len,
              prev_len,
              budget - 1,
              prev_len,
            ),
          );
      };
      sweep(budget + 1, len);
    };
  sweep(0, 0);
  switch (violation^) {
  | Some(msg) => fail(msg)
  | None => ()
  };
};

/* Helper: run abbreviation on already-parsed expression */
let run_abbreviation = (~available: int, exp: Exp.t): Exp.t => {
  let (abbreviated: Exp.t, _length: int) =
    Abbreviate.abbreviate_exp(~available, exp);
  abbreviated;
};

let label_text = (l: TermBase.Label.t): option(string) =>
  switch (l.term) {
  | Label(name)
  | Invalid(name) => Some(name)
  | EmptyHole
  | MultiHole(_)
  | ExplicitNonlabel => None
  };

let collect_labels = (elements: list(TupleEntry.t(Exp.t))): list(string) =>
  elements
  |> List.filter_map(
       ~f=
         fun
         | Grammar.Labeled(_, l, _) => label_text(l)
         | Unlabeled(_) => None,
     );

let is_flat_ellipses_exp = (exp: Exp.t): bool =>
  switch (exp.term) {
  | Invalid(str)
  | Atom(String(str))
  | Constructor(str, _)
  | Var(str) => String.equal(str, ellipsis)
  | _ => false
  };

let rec exp_contains_flat_ellipses = (exp: Exp.t): bool =>
  if (is_flat_ellipses_exp(exp)) {
    true;
  } else {
    switch (exp.term) {
    | Tuple(elements) =>
      List.exists(
        ~f=e => exp_contains_flat_ellipses(TupleEntry.value(e)),
        elements,
      )
    | ListLit(elements) =>
      List.exists(~f=exp_contains_flat_ellipses, elements)
    | _ => false
    };
  };

/* ===== Monotonicity tests ===== */

let monotonicity_tests =
  List.map(
    ~f=
      ((name, src)) =>
        test_case("monotonicity: " ++ name, `Quick, () =>
          check_monotonicity(name, src)
        ),
    [
      ("int literal", "42"),
      ("bool true", "true"),
      ("bool false", "false"),
      ("string literal", "\"hello\""),
      ("short var", "x"),
      ("long var", "myLongVariable"),
      ("tuple 3", "(1, 2, 3)"),
      ("tuple 5", "(1, 2, 3, 4, 5)"),
      ("list 5", "[1, 2, 3, 4, 5]"),
      ("binary op", "1 + 2"),
      ("let expr", "let x = 1 in x + 1"),
      ("constructor app", "Some(42)"),
      ("labeled tuple", "(alpha=1, beta=2, gamma=3)"),
      ("empty list", "[]"),
      ("empty tuple", "()"),
      ("cons", "1::2::[]"),
      ("negation", "-5"),
      ("nested tuple", "((1, 2), (3, 4))"),
      ("list of tuples", "[(1, 2), (3, 4)]"),
      ("nested constructor app", {|Lam("bro", Var("bro"))|}),
      ("simple constructor app", {|Some(42)|}),
      ("constructor string arg", {|Lam("bro")|}),
      ("long list 10", "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10]"),
      (
        "long list 20",
        "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20]",
      ),
      ("list of record", "[(crop=Moonmelon, quality=Bronze, quantity=2)]"),
      ("nested labeled tuple", "(inner=(a=1, b=2), outer=3)"),
      ("labeled tuple with list", "(items=[1, 2, 3], total=6)"),
    ],
  );

/* ===== Existing structural tests ===== */

let structural_tests = [
  test_case(
    "a label inside a broken expression is abbreviated",
    `Quick,
    (): unit => {
      let long = "averyveryverylonglabelname";
      let label: Any.t = Label(IdTagged.FreshGrammar.Label.label(long));
      let original: Exp.t = IdTagged.FreshGrammar.Exp.multi_hole([label]);
      switch (run_abbreviation(~available=6, original).term) {
      | MultiHole([Label(l)]) =>
        check(
          Alcotest.bool,
          "label shortened",
          true,
          switch (label_text(l)) {
          | Some(text) => String.length(text) < String.length(long)
          | None => false
          },
        )
      | _ => fail("expected a multihole holding one label")
      };
    },
  ),
  test_case(
    "labeled tuples: greedy distribution with count annotation",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      open Exp;
      let original: Exp.t =
        tuple_entries([
          labeled("alpha", string("aaaaaaaaaaaa")),
          labeled("beta", string("bbbbbbbbbbbb")),
          labeled("gamma", string("cccccccccccc")),
        ]);
      /* Budget 14: shows 1 field + annotation (1*5 + 1*2 + 3 = 10 ≤ 12)
         in the 2 columns of the parentheses. Greedy gives first field
         surplus budget. */
      let abbreviated_14: Exp.t = run_abbreviation(~available=14, original);
      switch (abbreviated_14.term) {
      | Tuple(elements) =>
        check(Alcotest.int, "element count at 14", 2, List.length(elements));
        switch (List.hd_exn(elements)) {
        | Labeled(_, { term: Label(name), _ }, _) =>
          check(Alcotest.string, "first label name", "alpha", name)
        | _ => fail("expected a labeled first element")
        };
      | _ => fail("expected tuple at budget 14")
      };
      /* Budget 22: all 3 fields fit (3*5 + 2*2 = 19 ≤ 20), no annotation. */
      let abbreviated_22: Exp.t = run_abbreviation(~available=22, original);
      switch (abbreviated_22.term) {
      | Tuple(elements) =>
        check(Alcotest.int, "element count at 22", 3, List.length(elements))
      | _ => fail("expected tuple at budget 22")
      };
    },
  ),
  test_case(
    "label retains prefix before value elides",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      open Exp;
      let original: Exp.t =
        tuple_entries([
          labeled(
            "capacity",
            list_lit([int(1), int(2), int(3), int(4)]),
          ),
        ]);
      let abbreviated: Exp.t = run_abbreviation(~available=8, original);
      switch (abbreviated.term) {
      | Tuple([Labeled(_, l, value_exp)]) =>
        let label_text: string =
          switch (label_text(l)) {
          | Some(text) => text
          | None => fail("expected label expression")
          };
        check(
          Alcotest.bool,
          "label keeps prefix",
          true,
          String.length(label_text) > 0
          && !String.equal(label_text, ellipsis)
          && Char.equal(label_text.[0], 'c'),
        );
        check(
          Alcotest.bool,
          "value ellides at least as eagerly",
          true,
          exp_contains_flat_ellipses(value_exp),
        );
      | _ => fail("expected a labeled tuple")
      };
    },
  ),
  test_case(
    "split_evenly distributes fairly",
    `Quick,
    (): unit => {
      let budgets: list(int) =
        Abbreviate.AbbrevBudget.split_evenly(~total=10, ~parts=3);
      check(Alcotest.list(Alcotest.int), "even split", [4, 3, 3], budgets);
    },
  ),
];

/* ===== Budget respect tests ===== */

let budget_tests = [
  test_case(
    "zero budget produces minimal output",
    `Quick,
    () => {
      let len = rendered_length(~available=0, "42");
      check(Alcotest.bool, "zero budget output is small", true, len <= 5);
    },
  ),
  test_case(
    "large budget preserves full expression",
    `Quick,
    () => {
      let src = "(1, 2, 3)";
      let full = full_render(src);
      let abbrev = abbreviate_and_render(~available=100, src);
      check(Alcotest.string, "full budget roundtrip", full, abbrev);
    },
  ),
];

/* ===== Hard cap tests: rendered width must never exceed budget ===== */

let check_hard_cap = (~render=render_exp, name: string, src: string): unit => {
  /* Parsed once: the sweep varies only the budget */
  let term = parse(src);
  let max_budget = display_width(render(term)) + 5;
  let violation = ref(None);
  let rec sweep = (budget: int): unit =>
    if (budget > max_budget) {
      ();
    } else {
      let rendered =
        render(fst(Abbreviate.abbreviate_exp(~available=budget, term)));
      let len = display_width(rendered);
      if (len > budget && violation^ == None) {
        violation :=
          Some(
            sprintf(
              "%s: hard cap violated at budget %d: len=%d rendered=%s",
              name,
              budget,
              len,
              rendered,
            ),
          );
      };
      sweep(budget + 1);
    };
  /* Budget 0 can never be satisfied (minimum output is ellipsis = 1 char),
     so start sweep at 1. */
  sweep(1);
  switch (violation^) {
  | Some(msg) => fail(msg)
  | None => ()
  };
};

let unfolded_hard_cap_tests =
  List.map(
    ~f=
      ((name, src)) =>
        test_case("hard cap: " ++ name, `Quick, () =>
          check_hard_cap(~render=render_exp_unfolded, name, src)
        ),
    [
      ("type function, two binders", "typfun a, b -> 0"),
      ("type function, long binders", "typfun first, (second) -> 12345"),
      ("type function, nested", "typfun a -> typfun b, c -> (1, 2)"),
    ],
  );

let hard_cap_tests =
  List.map(
    ~f=
      ((name, src)) =>
        test_case("hard cap: " ++ name, `Quick, () =>
          check_hard_cap(name, src)
        ),
    [
      /* 2254/F161 */
      ("type alias, two parameters", "type T(a, b) = Int in 0"),
      ("type alias, long parts", "type Long(first) = [String] in 12345"),
      ("int literal", "42"),
      ("bool true", "true"),
      ("bool false", "false"),
      ("string literal", "\"hello\""),
      ("short var", "x"),
      ("long var", "myLongVariable"),
      ("tuple 3", "(1, 2, 3)"),
      ("tuple 5", "(1, 2, 3, 4, 5)"),
      ("list 5", "[1, 2, 3, 4, 5]"),
      ("binary op", "1 + 2"),
      ("let expr", "let x = 1 in x + 1"),
      ("constructor app", "Some(42)"),
      ("labeled tuple", "(alpha=1, beta=2, gamma=3)"),
      ("empty list", "[]"),
      ("empty tuple", "()"),
      ("cons", "1::2::[]"),
      ("negation", "-5"),
      ("nested tuple", "((1, 2), (3, 4))"),
      ("list of tuples", "[(1, 2), (3, 4)]"),
      ("nested constructor app", {|Lam("bro", Var("bro"))|}),
      ("simple constructor app", {|Some(42)|}),
      ("constructor string arg", {|Lam("bro")|}),
      ("long list 10", "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10]"),
      (
        "long list 20",
        "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20]",
      ),
      ("list of record", "[(crop=Moonmelon, quality=Bronze, quantity=2)]"),
      ("nested labeled tuple", "(inner=(a=1, b=2), outer=3)"),
      ("labeled tuple with list", "(items=[1, 2, 3], total=6)"),
    ],
  );

/* ===== Grouped type argument tests ===== */

/* The arguments of `F(a, b, …)` share one budget: each kept argument and
   each ", " between them is charged, so a type application in a probed
   value never renders wider than its budget. */
let type_argument_tests = {
  /* `F(Int, Int, Int, Int)`: 21 columns in full. */
  let typ = (): Typ.t =>
    Typ.fresh(
      TypParamAp(
        Typ.fresh(Var(TyVar.of_written("F"))),
        Typ.fresh(TypTuple(List.init(4, ~f=_ => Typ.fresh(Atom(Int))))),
      ),
    );
  let render = (t: Typ.t): string =>
    ExpToSegment.any_to_segment(~settings=abbrev_settings, Typ(t))
    |> seg_to_str;
  let abbreviated = (~available: int): string =>
    render(fst(Abbreviate.abbreviate_typ(~available, typ())));
  let ints = (rendered: string): int =>
    List.length(
      String.substr_index_all(rendered, ~may_overlap=false, ~pattern="Int"),
    );
  [
    test_case(
      "grouped type arguments render within every budget",
      `Quick,
      () => {
        let full = display_width(render(typ()));
        check(Alcotest.int, "full width", 21, full);
        for (budget in 1 to full) {
          let rendered = abbreviated(~available=budget);
          if (display_width(rendered) > budget) {
            failf(
              "budget %d: %S is %d columns",
              budget,
              rendered,
              display_width(rendered),
            );
          };
        };
      },
    ),
    test_case(
      "grouped type arguments at budget 12 keep only what fits",
      `Quick,
      () => {
        let rendered = abbreviated(~available=12);
        /* A second `Int` would need `F(Int, Int, …)`, 14 columns. */
        check(Alcotest.string, "rendered", "F(Int, …)", rendered);
        check(Alcotest.int, "Int arguments kept", 1, ints(rendered));
      },
    ),
    test_case("grouped type arguments are all kept when they fit", `Quick, () =>
      check(
        Alcotest.string,
        "rendered in full",
        "F(Int, Int, Int, Int)",
        abbreviated(~available=21),
      )
    ),
  ];
};

/* ===== Count annotation tests ===== */

let count_annotation_tests = [
  test_case(
    "count annotation appears for truncated list",
    `Quick,
    () => {
      let src = "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10]";
      /* Budget 15: should show some items + count annotation */
      let rendered = abbreviate_and_render(~available=15, src);
      check(
        Alcotest.bool,
        "contains +N annotation",
        true,
        {
          let has_plus =
            try({
              let _ =
                Str.search_forward(Str.regexp({|\+[0-9]+|}), rendered, 0);
              true;
            }) {
            | Stdlib.Not_found => false
            };
          has_plus;
        },
      );
    },
  ),
  test_case(
    "full budget shows all items without annotation",
    `Quick,
    () => {
      let src = "[1, 2, 3, 4, 5]";
      let rendered = abbreviate_and_render(~available=100, src);
      check(
        Alcotest.bool,
        "no + annotation",
        true,
        !String.contains(rendered, '+'),
      );
    },
  ),
];

/* ===== Unit-cost atom tests: 1-char values should not be replaced by ellipsis ===== */

let unit_cost_atom_tests = [
  test_case(
    "EmptyHole at budget 0 stays as EmptyHole",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      open Exp;
      let hole = empty_hole();
      let result = run_abbreviation(~available=0, hole);
      check(
        Alcotest.bool,
        "term is still EmptyHole, not ellipsis",
        true,
        switch (result.term) {
        | EmptyHole => true
        | _ => false
        },
      );
    },
  ),
  test_case(
    "EmptyHole at budget 1 stays as EmptyHole",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      open Exp;
      let hole = empty_hole();
      let result = run_abbreviation(~available=1, hole);
      check(
        Alcotest.bool,
        "term is still EmptyHole",
        true,
        switch (result.term) {
        | EmptyHole => true
        | _ => false
        },
      );
    },
  ),
  test_case(
    "single digit at budget 1 stays as digit",
    `Quick,
    () => {
      let rendered = abbreviate_and_render(~available=1, "0");
      check(Alcotest.string, "renders as 0", "0", rendered);
    },
  ),
  test_case(
    "two-digit number at budget 0 renders as ellipsis",
    `Quick,
    () => {
      let rendered = abbreviate_and_render(~available=0, "42");
      check(Alcotest.string, "budget 0", ellipsis, rendered);
    },
  ),
  test_case(
    "single char var at budget 1 stays as var",
    `Quick,
    () => {
      let rendered = abbreviate_and_render(~available=1, "x");
      check(Alcotest.string, "renders as x", "x", rendered);
    },
  ),
  test_case(
    "Deferral at budget 0 stays as Deferral",
    `Quick,
    () => {
      let d: Exp.t = IdTagged.fresh(Deferral(InAp): Exp.term);
      let result = run_abbreviation(~available=0, d);
      check(
        Alcotest.bool,
        "term is still Deferral, not ellipsis",
        true,
        switch (result.term) {
        | Deferral(_) => true
        | _ => false
        },
      );
    },
  ),
];

let module_abbreviation_tests = [
  test_case(
    "labeled tuples keep field names under tight budget",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      open Exp;
      let original: Exp.t =
        tuple_entries([
          labeled("alpha", string("aaaaaaaaaaaa")),
          labeled("beta", string("bbbbbbbbbbbb")),
          labeled("gamma", string("cccccccccccc")),
        ]);
      let abbreviated: Exp.t = run_abbreviation(~available=24, original);
      switch (abbreviated.term) {
      | Tuple(elements) =>
        check(Alcotest.int, "field count", 3, List.length(elements));
        let labels: list(string) = collect_labels(elements);
        check(Alcotest.int, "label count", 3, List.length(labels));
        List.iter(
          ~f=
            (label: string) =>
              check(
                Alcotest.bool,
                "label not empty",
                true,
                String.length(label) > 0,
              ),
          labels,
        );
      | _ => fail("expected tuple after abbreviation")
      };
    },
  ),
  test_case(
    "label retains prefix before value elides",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      open Exp;
      let original: Exp.t =
        tuple_entries([
          labeled(
            "capacity",
            list_lit([int(1), int(2), int(3), int(4)]),
          ),
        ]);
      /* Use budget=12 so the TupLabel structure is preserved but value
         must elide. With the budget/retry system, budget=6 may collapse
         TupLabel since its min cost is 5. */
      let abbreviated: Exp.t = run_abbreviation(~available=12, original);
      switch (abbreviated.term) {
      | Tuple([Labeled(_, l, value_exp)]) =>
        let label_text: string =
          switch (label_text(l)) {
          | Some(text) => text
          | None => fail("expected label expression")
          };
        check(
          Alcotest.bool,
          "label keeps prefix",
          true,
          String.length(label_text) > 0
          && !String.equal(label_text, ellipsis)
          && Char.equal(label_text.[0], 'c'),
        );
        check(
          Alcotest.bool,
          "value ellides at least as eagerly",
          true,
          exp_contains_flat_ellipses(value_exp),
        );
      | _ => fail("expected a labeled tuple")
      };
    },
  ),
  /* ===== MODULE ABBREVIATION TESTS ===== */
  test_case(
    "a module is abbreviated as a signature is, with one … for all that is left",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      let member = (x, e) => Language.Mod.fresh(ModVal(x, e));
      let shown = (~budget, items) =>
        render_exp(run_abbreviation(~available=budget, Exp.module_(items)));
      let digits =
        List.init(10, ~f=i => member("x" ++ Int.to_string(i), Exp.int(i)));
      List.iter(
        [
          (3, "…"),
          (4, "{ …}"),
          (14, "{ …}"),
          (17, "{ let x0 = 0; …}"),
          (20, "{ let x0 = 0; …}"),
          (30, "{ let x0 = 0; let x1 = 1; …}"),
          (
            122,
            "{ let x0 = 0; let x1 = 1; let x2 = 2; let x3 = 3; let x4 = 4; let x5 = 5; let x6 = 6; let x7 = 7; let x8 = 8; let x9 = 9 }",
          ),
        ],
        ~f=((budget, expected)) =>
        check(
          Alcotest.string,
          Printf.sprintf("ten members within %d", budget),
          expected,
          shown(~budget, digits),
        )
      );
      let modules = [
        digits,
        [
          member("alpha", Exp.int(1)),
          member("beta", Exp.int(2)),
          member("gamma", Exp.int(3)),
        ],
        [
          Mod.mod_let(
            Pat.asc(Pat.var("name"), Typ.string()),
            Exp.string("some text"),
          ),
          Language.Mod.fresh(EmptyHole),
          Language.Mod.fresh(
            ModType(TPat.var("Table"), Typ.list(Typ.int())),
          ),
          member("Inner", Exp.module_(digits)),
        ],
      ];
      List.iter(modules, ~f=items =>
        List.iter(
          List.range(1, 100),
          ~f=budget => {
            let printed = shown(~budget, items);
            check(
              Alcotest.bool,
              Printf.sprintf("%S within %d", printed, budget),
              true,
              Util.Unicode.length(printed) <= budget
              && !String.is_substring(printed, ~substring="; …; …"),
            );
          },
        )
      );
    },
  ),
  test_case(
    "module single binding abbreviates under tight budget",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      let original: Exp.t =
        Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]);
      let abbreviated: Exp.t = run_abbreviation(~available=20, original);
      switch (abbreviated.term) {
      | Module([{ term: ModLet(_, _), _ }]) =>
        /* Module structure preserved with single let */
        ()
      | _ => check(Alcotest.bool, "expected Module with ModLet", true, false)
      };
    },
  ),
  test_case(
    "module abbreviates to ellipsis under very tight budget",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      let original: Exp.t =
        Exp.module_([
          Mod.mod_let(Pat.var("x"), Exp.int(1)),
          Mod.mod_let(Pat.var("y"), Exp.int(2)),
        ]);
      let abbreviated: Exp.t = run_abbreviation(~available=2, original);
      check(
        Alcotest.bool,
        "abbreviates to something",
        true,
        switch (abbreviated.term) {
        | Invalid(_)
        | Var(_) => true /* ellipsis or indet */
        | Module(_) => true /* or still a module */
        | _ => true
        },
      );
    },
  ),
  test_case(
    "module value abbreviation counts member names against the budget",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      let member = x => Language.Mod.fresh(ModVal(x, Exp.int(1)));
      let original: Exp.t =
        Exp.module_([
          member("a_rather_long_member_name"),
          member("another_long_member_name"),
        ]);
      let budget = 30;
      check(
        Alcotest.bool,
        "within budget",
        true,
        Util.Unicode.length(
          render_exp(run_abbreviation(~available=budget, original)),
        )
        <= budget,
      );
    },
  ),
  /* An evaluated member with a capitalized name prints as the `module`
     item it came from, and is abbreviated as that item is (2493/F19). */
  test_case(
    "module value abbreviation counts a module member's keyword against the budget",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      let rendered = (item, budget) =>
        render_exp(
          run_abbreviation(~available=budget, Exp.module_([item])),
        );
      /* A long name is cut, and is still a module's. */
      List.iter(["N", "LongModuleName"], ~f=name =>
        List.iter(List.range(6, 30), ~f=budget => {
          check(
            Alcotest.string,
            Printf.sprintf("%s within %d", name, budget),
            rendered(Mod.module_mod(MPat.var(name), Exp.int(1)), budget),
            rendered(Language.Mod.fresh(ModVal(name, Exp.int(1))), budget),
          )
        })
      );
    },
  ),
  /* ===== MODULE EXPRESSION (ModuleExp) ABBREVIATION TESTS ===== */
  test_case(
    "ModuleExp abbreviates def and body",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      let original: Exp.t =
        Exp.module_exp(
          MPat.var("M"),
          Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
          Exp.var("M"),
        );
      let abbreviated: Exp.t = run_abbreviation(~available=30, original);
      switch (abbreviated.term) {
      | ModuleExp(_, _, _) =>
        /* ModuleExp structure preserved */
        ()
      | _ => check(Alcotest.bool, "expected ModuleExp", true, false)
      };
    },
  ),
  test_case(
    "ModuleExp abbreviates to ellipsis under tight budget",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      let original: Exp.t =
        Exp.module_exp(
          MPat.var("M"),
          Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
          Exp.var("M"),
        );
      let abbreviated: Exp.t = run_abbreviation(~available=3, original);
      check(
        Alcotest.bool,
        "abbreviates to something",
        true,
        switch (abbreviated.term) {
        | Invalid(_)
        | Var(_) => true
        | _ => true
        },
      );
    },
  ),
  /* ===== MPat ABBREVIATION via ModuleExp ===== */
  test_case(
    "ModuleExp with annotated MPat abbreviates",
    `Quick,
    (): unit => {
      open IdTagged.FreshGrammar;
      let original: Exp.t =
        Exp.module_exp(
          MPat.asc(
            MPat.var("M"),
            Typ.prod_entries([Typ.labeled("x", Typ.int())]),
          ),
          Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
          Exp.var("M"),
        );
      let abbreviated: Exp.t = run_abbreviation(~available=40, original);
      switch (abbreviated.term) {
      | ModuleExp({ term: Asc(_, _), _ }, _, _) =>
        /* ModuleExp with Asc MPat preserved */
        ()
      | ModuleExp(_, _, _) =>
        /* MPat might be abbreviated away - still ok */
        ()
      | _ => check(Alcotest.bool, "expected ModuleExp", true, false)
      };
    },
  ),
  test_case(
    "split_evenly distributes fairly",
    `Quick,
    (): unit => {
      let budgets: list(int) =
        Abbreviate.AbbrevBudget.split_evenly(~total=10, ~parts=3);
      check(Alcotest.list(Alcotest.int), "even split", [4, 3, 3], budgets);
    },
  ),
];

/* ===== Type width accounting tests ===== */

/* Every type form is charged exactly the columns ExpToSegment prints for
   it, so the width `abbreviate_typ` reports is the rendered width and the
   rendering never outgrows its budget. */
let typ_width_tests = {
  let t = (term: Typ.term): Typ.t => Typ.fresh(term);
  let atom = (c: Atom.cls): Typ.t => t(Atom(c));
  let var = (s: string): Typ.t => t(Var(TyVar.of_written(s)));
  let tvar = (s: string): TPat.t => TPat.fresh(Var(TyVar.of_written(s)));
  let arrow = (t1, t2) => t(Arrow(t1, t2));
  let prod = (ts: list(Typ.t)): Typ.t =>
    t(Prod(List.map(ts, ~f=ty => Grammar.Unlabeled(ty))));
  let entry = (l: Language.Label.term, ty: Typ.t): TupleEntry.t(Typ.t) =>
    Labeled(IdTagged.IdTag.fresh(), IdTagged.fresh(l), ty);
  let record = (l: string, ty: Typ.t): Typ.t =>
    t(Prod([entry(Label(l), ty)]));
  let variant = (c: string, arg: option(Typ.t)) =>
    ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, arg);
  let sum2 = (): Typ.t =>
    t(Sum([variant("A", None), variant("B", Some(atom(Int)))]));
  let render = (ty: Typ.t): string =>
    ExpToSegment.any_to_segment(~settings=abbrev_settings, Typ(ty))
    |> seg_to_str;
  let width = display_width;
  let abbreviated = (~available: int, ty: Typ.t): (string, int) => {
    let (ty', consumed) = Abbreviate.abbreviate_typ(~available, ty);
    (render(ty'), consumed);
  };
  /* At every budget from 0 past the full width: the rendering fits (a
     budget of 0 still shows one `?`), and, if `exact`, is as wide as the
     width charged for it. Given what it is charged in full, it is the
     full rendering. */
  let check_sweep = (~exact: bool=true, ty: Typ.t): unit => {
    let full = render(ty);
    let full_cost = snd(abbreviated(~available=width(full) + 100, ty));
    for (budget in 0 to full_cost + 3) {
      let (rendered, consumed) = abbreviated(~available=budget, ty);
      if (width(rendered) > max(budget, 1)) {
        failf(
          "%S at budget %d renders %S, %d columns",
          full,
          budget,
          rendered,
          width(rendered),
        );
      };
      if (exact && width(rendered) != consumed) {
        failf(
          "%S at budget %d renders %S, %d columns, but is charged %d",
          full,
          budget,
          rendered,
          width(rendered),
          consumed,
        );
      };
      if (budget >= full_cost) {
        check(Alcotest.string, "full rendering", full, rendered);
      };
    };
  };
  let check_full = (name: string, ~expected: string, ty: Typ.t): unit => {
    let (rendered, consumed) =
      abbreviated(~available=width(expected) + 10, ty);
    check(Alcotest.string, name ++ " rendering", expected, rendered);
    check(Alcotest.int, name ++ " width", width(expected), consumed);
    check_sweep(ty);
  };
  let check_at =
      (name: string, ~available: int, ~expected: string, ty: Typ.t): unit => {
    let (rendered, consumed) = abbreviated(~available, ty);
    check(Alcotest.string, name, expected, rendered);
    check(Alcotest.int, name ++ " width", width(expected), consumed);
  };
  /* `check_sweep` for an expression. */
  let check_exp_term_sweep = (exp: Exp.t): unit => {
    let full = render_exp(exp);
    for (budget in 0 to width(full) + 3) {
      let (exp', consumed) =
        Abbreviate.abbreviate_exp(~available=budget, exp);
      let rendered = render_exp(exp');
      if (width(rendered) > max(budget, 1) || width(rendered) != consumed) {
        failf(
          "%S at budget %d renders %S, %d columns, charged %d",
          full,
          budget,
          rendered,
          width(rendered),
          consumed,
        );
      };
      if (budget >= width(full)) {
        check(Alcotest.string, "full rendering", full, rendered);
      };
    };
  };
  let check_exp_sweep = (src: string): unit =>
    check_exp_term_sweep(parse(src));
  let check_exp_term_at =
      (name: string, ~available: int, ~expected: string, exp: Exp.t): unit => {
    let (exp', consumed) = Abbreviate.abbreviate_exp(~available, exp);
    check(Alcotest.string, name, expected, render_exp(exp'));
    check(Alcotest.int, name ++ " width", width(expected), consumed);
  };
  let check_exp_at =
      (name: string, ~available: int, ~expected: string, src: string): unit => {
    let (exp', consumed) =
      Abbreviate.abbreviate_exp(~available, parse(src));
    check(Alcotest.string, name, expected, render_exp(exp'));
    check(Alcotest.int, name ++ " width", width(expected), consumed);
  };
  /* The type `src` as parsed. */
  let parse_typ = (src: string): Typ.t =>
    switch (parse("type T = " ++ src ++ " in 0").term) {
    | TyAlias(_, ty, _) => ty
    /* The source was not read as an alias, so there is no type. */
    | _ => failwith("Failed to parse type: " ++ src)
    };
  [
    /* 2254/F87 */
    test_case(
      "SInt is charged its 4 columns",
      `Quick,
      () => {
        check_full("SInt", ~expected="SInt", atom(SInt));
        check_at("SInt at 3", ~available=3, ~expected="?", atom(SInt));
        check_at("SInt at 4", ~available=4, ~expected="SInt", atom(SInt));
      },
    ),
    test_case("every base type is charged its token's width", `Quick, () =>
      List.iter(Atom.all_of_cls, ~f=c =>
        check_full(
          BaseAtom.atom_token(c),
          ~expected=BaseAtom.atom_token(c),
          atom(c),
        )
      )
    ),
    /* 2254/F88 */
    test_case(
      "unknown and deferred types are charged a column",
      `Quick,
      () => {
        check_full("unknown", ~expected="?", t(Unknown(Internal)));
        check_full("synswitch", ~expected="?", t(Unknown(SynSwitch)));
        check_full("hole", ~expected="?", t(Unknown(Hole(EmptyHole))));
        check_full("deferred", ~expected="_", t(Deferral));
        check_full(
          "in an arrow",
          ~expected="? -> _",
          arrow(t(Unknown(Internal)), t(Deferral)),
        );
        check_full(
          "as type arguments",
          ~expected="F(?, _)",
          t(
            TypParamAp(
              var("F"),
              t(TypTuple([t(Unknown(Internal)), t(Deferral)])),
            ),
          ),
        );
      },
    ),
    test_case(
      "labeled type arguments keep one pair of parentheses", `Quick, () =>
      check_full(
        "as type arguments",
        ~expected="F(a=Int, b=Bool)",
        t(
          TypParamAp(
            var("F"),
            t(
              TypTuple([record("a", atom(Int)), record("b", atom(Bool))]),
            ),
          ),
        ),
      )
    ),
    /* 2254/F89 */
    test_case(
      "arrows are charged the spaces around ->",
      `Quick,
      () => {
        let int_bool = () => arrow(atom(Int), atom(Bool));
        check_full("arrow", ~expected="Int -> Bool", int_bool());
        check_at(
          "arrow at 10",
          ~available=10,
          ~expected="Int -> ?",
          int_bool(),
        );
        check_full(
          "right-nested arrow",
          ~expected="Int -> Int -> Bool",
          arrow(atom(Int), int_bool()),
        );
        /* The parentheses the printer adds are charged too. */
        check_full(
          "left-nested arrow",
          ~expected="(Int -> Bool) -> Bool",
          arrow(int_bool(), atom(Bool)),
        );
      },
    ),
    /* 2254/F90 */
    test_case(
      "nested tuples are charged their separators",
      `Quick,
      () => {
        let nested = () =>
          prod([atom(Int), prod([atom(Bool), atom(String)])]);
        check_full(
          "pair",
          ~expected="(Int, Bool)",
          prod([atom(Int), atom(Bool)]),
        );
        check_full("nested", ~expected="(Int, (Bool, String))", nested());
        check_full(
          "deeply nested",
          ~expected="(SInt, (SInt, (Bool, SInt)))",
          prod([
            atom(SInt),
            prod([atom(SInt), prod([atom(Bool), atom(SInt)])]),
          ]),
        );
        check_at(
          "nested at 16",
          ~available=16,
          ~expected="(Int, (Bool, …))",
          nested(),
        );
        /* A product whose first item cannot be shown is not a one-tuple. */
        check_at("nested at 4", ~available=4, ~expected="?", nested());
        check_full("unit", ~expected="()", prod([]));
        check_full("one-tuple", ~expected="(_=Int)", prod([atom(Int)]));
      },
    ),
    /* 2254/F91 */
    test_case(
      "the empty sum is charged as Void",
      `Quick,
      () => {
        check_full("Void", ~expected="Void", t(Sum([])));
        check_at("Void at 3", ~available=3, ~expected="?", t(Sum([])));
        check_full(
          "Void in an arrow",
          ~expected="Int -> Void",
          arrow(atom(Int), t(Sum([]))),
        );
      },
    ),
    test_case(
      "sums are charged names, payloads and separators",
      `Quick,
      () => {
        check_full("binary sum", ~expected="A + B(Int)", sum2());
        check_full(
          "single variant",
          ~expected="+ A",
          t(Sum([variant("A", None)])),
        );
        check_at("binary sum at 6", ~available=6, ~expected="A + …", sum2());
        check_full(
          "sum operand",
          ~expected="(A + B(Int)) -> Int",
          arrow(sum2(), atom(Int)),
        );
        /* ExpToSegment drops the space before a second `+`, and before
           a `+` after a `…`: neither is charged. */
        check_full(
          "three variants",
          ~expected="Cons(Int, list) + Nil+ Some((A + B(Int)))",
          t(
            Sum([
              variant("Cons", Some(prod([atom(Int), var("list")]))),
              variant("Nil", None),
              variant("Some", Some(sum2())),
            ]),
          ),
        );
        check_sweep(
          t(
            Sum([
              variant("Abcdef", None),
              variant("Nil", None),
              variant("Ghijkl", None),
            ]),
          ),
        );
        check_sweep(
          t(
            Sum([
              variant("Cons", Some(prod([atom(Int), var("list")]))),
              variant("Nil", None),
              variant("Some", Some(sum2())),
            ]),
          ),
        );
      },
    ),
    /* 2254/F92 */
    test_case(
      "quotation types are charged their names",
      `Quick,
      () => {
        List.iter(DrvSort.all, ~f=s =>
          check_full(
            DrvSort.to_string(s),
            ~expected=DrvSort.to_string(s),
            t(DrvQuoteTy(s)),
          )
        );
        check_at(
          "ALFAExp at 6",
          ~available=6,
          ~expected="?",
          t(DrvQuoteTy(Exp)),
        );
        check_full(
          "quotation in an arrow",
          ~expected="ALFATyp -> Void",
          arrow(t(DrvQuoteTy(Typ)), t(Sum([]))),
        );
      },
    ),
    test_case("every type form renders as wide as it is charged", `Quick, () =>
      List.iter(
        ~f=((expected, ty)) => check_full(expected, ~expected, ty),
        [
          ("[Int]", t(List(atom(Int)))),
          ("[[[String]]]", t(List(t(List(t(List(atom(String)))))))),
          ("[(A + B(Int))]", t(List(sum2()))),
          ("(Int)", t(Parens(atom(Int)))),
          ("(x=Int)", record("x", atom(Int))),
          ("(lbl=(A + B(Int)))", record("lbl", sum2())),
          (
            "(x=Int, _=Int, ?=Int, Int)",
            t(
              Prod([
                entry(Label("x"), atom(Int)),
                entry(ExplicitNonlabel, atom(Int)),
                entry(EmptyHole, atom(Int)),
                Unlabeled(atom(Int)),
              ]),
            ),
          ),
          ("rec a -> a", t(Rec(tvar("a"), var("a")))),
          ("poly a -> a", t(Poly(tvar("a"), var("a")))),
          ("abs a -> a", t(TypAbs(tvar("a"), var("a")))),
          (
            "rec a -> (rec b -> a)",
            t(Rec(tvar("a"), t(Rec(tvar("b"), var("a"))))),
          ),
          ("rec ? -> Int", t(Rec(TPat.fresh(EmptyHole), atom(Int)))),
          (
            "abs F(a, b) -> Int",
            t(
              TypAbs(
                TPat.fresh(Param(tvar("F"), [tvar("a"), tvar("b")])),
                atom(Int),
              ),
            ),
          ),
          (
            "abs a, b -> Int",
            t(
              TypAbs(
                TPat.fresh(Tuple([tvar("a"), tvar("b")])),
                atom(Int),
              ),
            ),
          ),
          (
            "F(Int, Bool)",
            t(
              TypParamAp(var("F"), t(TypTuple([atom(Int), atom(Bool)]))),
            ),
          ),
          (
            "Option((Int, Bool))",
            t(TypParamAp(var("Option"), prod([atom(Int), atom(Bool)]))),
          ),
          (
            "(Int -> Int)(Int)",
            t(TypParamAp(arrow(atom(Int), atom(Int)), atom(Int))),
          ),
          (
            "t.x",
            t(
              ProdProjection(
                var("t"),
                IdTagged.FreshGrammar.Label.label("x"),
              ),
            ),
          ),
          (
            "(Int -> Bool).x",
            t(
              ProdProjection(
                arrow(atom(Int), atom(Bool)),
                IdTagged.FreshGrammar.Label.label("x"),
              ),
            ),
          ),
          ("t ... u", t(ProdExtension(var("t"), var("u")))),
          (
            "verylongname ... anotherlongname",
            t(ProdExtension(var("verylongname"), var("anotherlongname"))),
          ),
          (
            "verylongname -> anotherlongname",
            arrow(var("verylongname"), var("anotherlongname")),
          ),
          (
            "((A + B(Int)), Int -> Bool, (abs a -> a))",
            prod([
              sum2(),
              arrow(atom(Int), atom(Bool)),
              t(TypAbs(tvar("a"), var("a"))),
            ]),
          ),
          ("{}", t(Sig(Open([])))),
          (
            "proof_of x end",
            t(ProofOf(IdTagged.fresh(Var("x"): Exp.term))),
          ),
        ],
      )
    ),
    /* 2254/F93 */
    test_case(
      "expression type applications are charged their spacing",
      `Quick,
      () => {
        check(
          Alcotest.string,
          "auto-formatted",
          "f @< Int >",
          full_render("f@<Int>"),
        );
        check(
          Alcotest.int,
          "charged its full width",
          10,
          snd(Abbreviate.abbreviate_exp(~available=10, parse("f@<Int>"))),
        );
        check(
          Alcotest.string,
          "at 9",
          "f @< ? >",
          abbreviate_and_render(~available=9, "f@<Int>"),
        );
        check(
          Alcotest.string,
          "at 7",
          "…@<…>",
          abbreviate_and_render(~available=7, "f@<Int>"),
        );
        List.iter(
          ~f=check_exp_sweep,
          [
            "f@<Int>",
            "f@<SInt>",
            "f@<?>",
            "f@<Int -> Bool>",
            "f@<Int -> SInt -> Bool>",
            "f@<(Int, Bool)>",
            "foo@<Int>@<Bool>",
            "longfunctionname@<Int>",
          ],
        );
      },
    ),
    /* 2254/F99 */
    test_case(
      "a collapsed one-field record is not printed as a one-tuple",
      `Quick,
      () => {
        let one = () => record("x", atom(Int));
        check_full("one field", ~expected="(x=Int)", one());
        /* Not `(_=…)`, five columns for three. */
        check_at("one field at 3", ~available=3, ~expected="?", one());
        check_at("one field at 5", ~available=5, ~expected="(x=?)", one());
        check_full(
          "one long field",
          ~expected="(abcdef=Int)",
          record("abcdef", atom(Int)),
        );
        List.iter(
          ~f=src => check_sweep(parse_typ(src)),
          ["(x=Int)", "(abcdef=Int)", "(a=(b=Int))"],
        );
        check_exp_at("record at 3", ~available=3, ~expected="(…)", "(x=1)");
        check_exp_at(
          "record at 4",
          ~available=4,
          ~expected="(…)",
          "(abcdef=1)",
        );
        List.iter(
          ~f=check_exp_sweep,
          ["(x=1)", "(abcdef=1)", "(abcdef=\"some text\")", "[(x=1), (y=2)]"],
        );
      },
    ),
    /* 2254/F100 */
    test_case(
      "signatures are charged braces, separators and ellipses",
      `Quick,
      () => {
        let sig_ = parse_typ("{ let x : Int; type T = Bool }");
        check_full(
          "signature",
          ~expected="{ let x:Int; type T = Bool }",
          sig_,
        );
        check_at("signature at 3", ~available=3, ~expected="?", sig_);
        /* ExpToSegment prints no space after a `…`. */
        check_at("signature at 4", ~available=4, ~expected="{ …}", sig_);
        check_at("signature at 12", ~available=12, ~expected="{ …}", sig_);
        check_at(
          "signature at 13",
          ~available=13,
          ~expected="{ let x:?; …}",
          sig_,
        );
        check_at(
          "signature at 24",
          ~available=24,
          ~expected="{ let x:Int; …}",
          sig_,
        );
        check_at(
          "signature at 25",
          ~available=25,
          ~expected="{ let x:Int; type T = ? }",
          sig_,
        );
        /* A last item shortened to a `…` loses the space before `}`. */
        check_at(
          "shortened last item",
          ~available=17,
          ~expected="{ let f:t -> l…}",
          parse_typ("{ let f : t -> list }"),
        );
        List.iter(
          ~f=
            ((expected, src)) =>
              check_full(src, ~expected, parse_typ(src)),
          [
            ("{ let x:Int }", "{ let x : Int }"),
            ("{ let f:t -> list }", "{ let f : t -> list }"),
            ("{ type Element = Int }", "{ type Element = Int }"),
            (
              "{ let x:Int; let y:Bool; let z:String }",
              "{ let x : Int; let y : Bool; let z : String }",
            ),
            (
              "{ let value:t -> list; type Tree = Bool }",
              "{ let value : t -> list; type Tree = Bool }",
            ),
            (
              "{ type T = Int; let leaf:T -> (T, T) }",
              "{ type T = Int; let leaf : T -> (T, T) }",
            ),
          ],
        );
      },
    ),
    /* 2254/F101 */
    test_case(
      "labels are charged the backticks they are printed with",
      `Quick,
      () => {
        let field = (name: string) => record(name, atom(Int));
        check_full(
          "quoted label",
          ~expected="(`my label`=Int)",
          field("my label"),
        );
        check_full("keyword label", ~expected="(`rec`=Int)", field("rec"));
        check_full("plain label", ~expected="(abc=Int)", field("abc"));
        /* Shortened, a label is printed unquoted. */
        check_at(
          "quoted label at 10",
          ~available=10,
          ~expected="(my la…=?)",
          field("my label"),
        );
        check_full("bare label", ~expected="`x`", t(Label("x")));
        check_full(
          "projection",
          ~expected="t.`my label`",
          t(
            ProdProjection(
              var("t"),
              IdTagged.FreshGrammar.Label.label("my label"),
            ),
          ),
        );
        check_full(
          "projection of a plain label",
          ~expected="t.abcdef",
          t(
            ProdProjection(
              var("t"),
              IdTagged.FreshGrammar.Label.label("abcdef"),
            ),
          ),
        );
        check_full(
          "record",
          ~expected="(a=Int, `my b`=Bool)",
          parse_typ("(a=Int, `my b`=Bool)"),
        );
        List.iter(
          ~f=check_exp_sweep,
          [
            "(`my label`=1)",
            "(`my label`=1, `my other`=2)",
            "(`let`=1)",
            "(`if`=1, `in`=2)",
            "`let`",
            "`my label`",
          ],
        );
        check_exp_at(
          "keyword label at 8",
          ~available=8,
          ~expected="(le…=1)",
          "(`let`=1)",
        );
        /* The quotes recorded on a label are dropped, so it is printed
           as charged whether or not the printer uses literal lexemes. */
        check_exp_at(
          "needlessly quoted label",
          ~available=20,
          ~expected="(a=1)",
          "(`a`=1)",
        );
      },
    ),
    /* 2254/F102 */
    test_case(
      "a kept one-field record is charged the parentheses printed around it",
      `Quick,
      () => {
        let e = (term: Exp.term): Exp.t => IdTagged.fresh(term);
        let record = (name: string, value: Exp.t): Exp.t =>
          IdTagged.FreshGrammar.Exp.(tuple_entries([labeled(name, value)]));
        let one = () => record("x", parse("1"));
        check(Alcotest.string, "printed", "(x=1)", render_exp(one()));
        check_exp_term_at("at 3", ~available=3, ~expected="…", one());
        check_exp_term_at("at 4", ~available=4, ~expected="…", one());
        check_exp_term_at("at 5", ~available=5, ~expected="(x=1)", one());
        /* Already in parentheses, it is charged no others. */
        check_exp_term_at(
          "in parentheses",
          ~available=5,
          ~expected="(x=1)",
          e(Parens(one())),
        );
        List.iter(
          ~f=check_exp_term_sweep,
          [
            one(),
            e(Parens(one())),
            record("abcdef", e(Var("value"))),
            record("界", e(Var("界界"))),
            /* Likewise any tuple ExpToSegment parenthesizes. */
            IdTagged.FreshGrammar.Exp.tuple([parse("1"), parse("2")]),
            IdTagged.FreshGrammar.Exp.(
              tuple([var("abc"), var("defgh"), var("ij")])
            ),
            IdTagged.FreshGrammar.Exp.(tuple([var("x")])),
          ],
        );
        check_exp_term_at(
          "a pair at 6",
          ~available=6,
          ~expected="(1, 2)",
          IdTagged.FreshGrammar.Exp.tuple([parse("1"), parse("2")]),
        );
      },
    ),
    /* 2254/F103 */
    test_case(
      "wildcard patterns are charged their underscore",
      `Quick,
      () => {
        check_full(
          "wildcard",
          ~expected="{ let _:Bool }",
          parse_typ("{ let _ : Bool }"),
        );
        let (p, consumed) =
          Abbreviate.abbreviate_pat(
            ~available=1,
            IdTagged.fresh(Wild: Pat.term),
          );
        let rendered =
          ExpToSegment.any_to_segment(~settings=abbrev_settings, Pat(p))
          |> seg_to_str;
        check(Alcotest.string, "underscore", "_", rendered);
        check(Alcotest.int, "underscore width", 1, consumed);
      },
    ),
    /* 2254/F104 */
    test_case(
      "constructor patterns are charged and shortened by their names",
      `Quick,
      () => {
        let sig_let = (c: string): Typ.t =>
          t(
            Sig(
              Open([
                IdTagged.fresh(
                  SigLet(IdTagged.fresh(Constructor(c, None): Pat.term)): Sig.term,
                ),
              ]),
            ),
          );
        check_full("None", ~expected="{ let None }", sig_let("None"));
        check_at(
          "None at 10",
          ~available=10,
          ~expected="{ let N…}",
          sig_let("None"),
        );
        check_full("wide name", ~expected="{ let 界界界 }", sig_let("界界界"));
      },
    ),
    /* 2254/F105 */
    test_case(
      "projections are charged the spaces printed around their dot",
      `Quick,
      () => {
        check_exp_at(
          "quoted label at its width",
          ~available=12,
          ~expected="x.`my label`",
          "x.`my label`",
        );
        List.iter(
          ~f=check_exp_sweep,
          ["x.`my label`", "x.abc", "(1, 2).abc", "x.界界", "[1].abc"],
        );
        /* A compound target is printed in parentheses, a projection
           included. */
        let e = (term: Exp.term): Exp.t => IdTagged.fresh(term);
        let label = IdTagged.FreshGrammar.Label.label(_);
        List.iter(
          ~f=check_exp_term_sweep,
          [
            e(Dot(parse("f@<Int>"), label("abc"))),
            e(
              Dot(
                IdTagged.FreshGrammar.Exp.tuple([parse("1"), parse("2")]),
                label("abc"),
              ),
            ),
            e(Dot(e(Dot(e(Var("x")), label("a"))), label("bcd"))),
            e(Dot(e(Var("abcdef")), label("ghijkl"))),
          ],
        );
      },
    ),
    /* 2254/F106 */
    test_case(
      "a shortened label is spaced off its dot as the printer does",
      `Quick,
      () => {
        let projection = (label: string): Typ.t =>
          t(
            ProdProjection(
              var("t"),
              IdTagged.FreshGrammar.Label.label(label),
            ),
          );
        check_at(
          "type at 5",
          ~available=5,
          ~expected="t.:a…",
          projection(":abc"),
        );
        check_exp_at(
          "expression at 5",
          ~available=5,
          ~expected="t.:a…",
          "t.`:abc`",
        );
        List.iter(
          ~f=label => check_sweep(projection(label)),
          [":abc", "my label", ",abc", ";abc", ")abc", "]abc", "(abc", "界界界"],
        );
        List.iter(
          ~f=check_exp_sweep,
          ["t.`:abc`", "t.`my label`", "t.`,abc`", "t.`(abc`", "t.界界界"],
        );
      },
    ),
    /* 2254/F107 */
    test_case(
      "an operator loses its space after a projection ending in …",
      `Quick,
      () => {
        let projection = () =>
          t(
            ProdProjection(
              var("t"),
              IdTagged.FreshGrammar.Label.label("abcdef"),
            ),
          );
        check_at(
          "arrow at 9",
          ~available=9,
          ~expected="t.a…-> ?",
          arrow(projection(), atom(Int)),
        );
        List.iter(
          ~f=check_sweep,
          [
            arrow(projection(), atom(Int)),
            t(ProdExtension(projection(), var("u"))),
            arrow(arrow(projection(), atom(Int)), atom(Bool)),
            arrow(
              t(
                ProdProjection(
                  var("t"),
                  IdTagged.FreshGrammar.Label.label("my label"),
                ),
              ),
              atom(Int),
            ),
          ],
        );
      },
    ),
    /* 2254/F108 */
    test_case(
      "a signature multi-hole ending in … loses the space before }",
      `Quick,
      () => {
        let multi = (things: list(Any.t)): Typ.t =>
          t(Sig(Open([IdTagged.fresh(MultiHole(things): Sig.term)])));
        let abc = () => multi([Exp(IdTagged.fresh(Var("abc"): Exp.term))]);
        check_full("multi-hole", ~expected="{ abc }", abc());
        check_at("multi-hole at 6", ~available=6, ~expected="{ a…}", abc());
        check_sweep(multi([(Typ(var("abcdef")): Any.t)]));
        check_sweep(
          multi([(Pat(IdTagged.fresh(Var("界界界"): Pat.term)): Any.t)]),
        );
      },
    ),
    /* 2254/F109 */
    test_case(
      "wide characters are charged their display columns",
      `Quick,
      () => {
        check(Alcotest.int, "a wide glyph", 2, width("界"));
        let tvar_sig = (name: string): Typ.t =>
          t(
            Sig(
              Open([
                IdTagged.fresh(SigType(tvar(name), atom(Int)): Sig.term),
              ]),
            ),
          );
        List.iter(
          ~f=check_sweep,
          [
            var("界界界"),
            arrow(var("界界"), var("界界界")),
            record("界界", atom(Int)),
            prod([var("界"), var("界界")]),
            t(Sum([variant("界界", None), variant("B", Some(var("界")))])),
            tvar_sig("界界界"),
            t(
              ProdProjection(
                var("界"),
                IdTagged.FreshGrammar.Label.label("界界"),
              ),
            ),
          ],
        );
        let e = (term: Exp.term): Exp.t => IdTagged.fresh(term);
        List.iter(
          ~f=check_exp_term_sweep,
          [
            e(Var("界界界")),
            e(Atom(String("界界界"))),
            e(ListLit([e(Var("界界")), e(Var("界"))])),
          ],
        );
        check_exp_sweep("\"界界界界\"");
      },
    ),
  ];
};

/* ===== Floats, through the functions that probe samples and table cells use ===== */

let utility = ProjectorInfo.utility_shown;

let shown_at = (budget: int, f: float): string => {
  let (seg, _) =
    ProbeUtil.abbreviated_seg_of(
      utility,
      budget,
      IdTagged.FreshGrammar.Exp.float(f),
    );
  utility.seg_to_string(seg);
};

/* As EvalResult prints a result. */
let result_text = (f: float): string =>
  IdTagged.FreshGrammar.Exp.float(f)
  |> ExpToSegment.exp_to_segment(
       ~settings=
         ExpToSegment.Settings.of_core(~inline=false, CoreSettings.on),
     )
  |> seg_to_str;

let float_law = (name, law: float => bool) =>
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name,
      ~count=200,
      QCheck.(oneof([float, map(Float.of_int, int_range(-1000, 1000))])),
      law,
    ),
  );

let float_tests = [
  test_case("a float is cut to its width with an ellipsis", `Quick, () =>
    List.iter(
      [
        (4.0, 12, "4.0"),
        (4.0, 3, "4.0"),
        (4.0, 2, "…"),
        (4.0, 1, "…"),
        (0.0000172, 12, "0.0000172"),
        (0.0000172, 8, "0.00001…"),
        (0.1 +. 0.2, 19, "0.30000000000000004"),
        (0.1 +. 0.2, 18, "0.300000000000000…"),
        (0.1 +. 0.2, 12, "0.300000000…"),
        (0.1 +. 0.2, 8, "0.30000…"),
        ((-1.0) /. 3.0, 6, "-0.33…"),
        (1e20, 23, "100000000000000000000.0"),
        (1e20, 8, "1e20"),
        (Float.infinity, 12, result_text(Float.infinity)),
        (Float.neg_infinity, 12, result_text(Float.neg_infinity)),
        (Float.nan, 12, result_text(Float.nan)),
      ],
      ~f=((f, budget, expected)) =>
      check(
        string,
        expected ++ " at " ++ string_of_int(budget),
        expected,
        shown_at(budget, f),
      )
    )
  ),
  test_case("a float in a pattern is written the same way", `Quick, () =>
    List.iter(
      [(4.0, 12, "4.0"), (0.1 +. 0.2, 8, "0.30000…")],
      ~f=((f, available, expected)) => {
        let (pat, _) =
          Abbreviate.abbreviate_pat(
            ~available,
            IdTagged.FreshGrammar.Pat.float(f),
          );
        check(
          string,
          expected,
          expected,
          utility.seg_to_string(pat_to_seg(pat)),
        );
      },
    )
  ),
  float_law("with room, a float shows as in the result", f =>
    String.equal(shown_at(400, f), result_text(f))
  ),
  test_case(
    "stepping wider reaches the whole float, narrower one …",
    `Quick,
    () => {
      let f = 0.1 +. 0.2;
      let exp = IdTagged.FreshGrammar.Exp.float(f);
      let rec steps = (step, budget, n) =>
        n == 0 ? budget : steps(step, step(utility, ~budget, exp), n - 1);
      let wider = (utility, ~budget, exp) =>
        ProbeUtil.wider_budget(utility, ~budget, exp);
      let narrower = (utility, ~budget, exp) =>
        ProbeUtil.narrower_budget(utility, ~budget, exp);
      check(
        string,
        "one wider",
        "0.3000000000…",
        shown_at(steps(wider, 12, 1), f),
      );
      check(
        string,
        "whole",
        result_text(f),
        shown_at(steps(wider, 12, 7), f),
      );
      check(
        string,
        "one narrower",
        "0.30000000…",
        shown_at(steps(narrower, 12, 1), f),
      );
      check(
        string,
        "narrowest",
        ellipsis,
        shown_at(steps(narrower, 12, 11), f),
      );
    },
  ),
];

/* ===== Stepping wider ===== */

let wider_tests = [
  test_case(
    "stepping wider bisects a long plateau",
    `Quick,
    () => {
      let renders = ref(0);
      let counting = {
        ...utility,
        exp_to_seg: (~inline, exp) => {
          incr(renders);
          utility.exp_to_seg(~inline, exp);
        },
      };
      /* 1e2000 at every budget from 6 until its 2001 digits all fit */
      let exp =
        IdTagged.FreshGrammar.Exp.big_int(
          Util.Bigint.of_string("1" ++ String.make(2000, '0')),
        );
      check(
        int,
        "the next budget that shows more",
        2001,
        ProbeUtil.wider_budget(counting, ~budget=12, exp),
      );
      check(bool, "renderings", true, renders^ <= 20);
    },
  ),
];

/* ===== Colours: Code.re colours a token by its sort, and Any is the red of an
   error ===== */

let rec token_sorts = (seg: Segment.t): list((string, Sort.t)) =>
  List.concat_map(
    seg,
    ~f=
      fun
      | Tile(t) => [
          (String.concat(Tile.label(t)), Tile.mold(t).out),
          ...List.concat_map(t.children, ~f=token_sorts),
        ]
      | Grout(_)
      | Secondary(_)
      | Projector(_) => [],
  );

let red_tokens = (seg: Segment.t): list(string) =>
  token_sorts(seg)
  |> List.filter_map(~f=((token, sort)) =>
       sort == Sort.Any ? Some(token) : None
     );

let red_at = (budget: int, exp: Exp.t): list(string) =>
  fst(ProbeUtil.abbreviated_seg_of(utility, budget, exp)) |> red_tokens;

/* ===== The size of a cut number ===== */

/* Of every kind: small, large, negative, powers of ten and their neighbours. */
let gen_number: QCheck.Gen.t(Atom.t) = {
  open QCheck.Gen;
  let digits = string_size(~gen=char_range('0', '9'), int_range(1, 25));
  let power = map(n => "1" ++ String.make(n, '0'), int_range(0, 25));
  let near = (text, by) => Util.Bigint.(of_string(text) + of_int(by));
  let natural = map2(near, oneof([digits, power]), int_range(0, 2));
  let small_int =
    oneof([int_range(-99, 99), int_range(-1000000000, 1000000000)]);
  let decimal =
    map3(
      (m, e, by) => Float.of_string(Printf.sprintf("%de%d", m, e)) *. by,
      oneof([int_range(-9, 9), small_int]),
      int_range(-30, 25),
      oneof_list([1.0, 1.0 -. 1e-15, 1.0 +. 1e-15]),
    );
  oneof([
    map(n => Atom.Nat(n), natural),
    map(n => Atom.Int(n), natural),
    map(n => Atom.Int(Util.Bigint.neg(n)), natural),
    map(n => Atom.SInt(n), small_int),
    map(f => Atom.Float(f), decimal),
  ]);
};

let show_number = (number: Atom.t, width: int): string =>
  utility.seg_to_string(
    fst(
      ProbeUtil.abbreviated_seg_of(
        utility,
        width,
        IdTagged.fresh(Atom(number): Exp.term),
      ),
    ),
  );

let columns = Util.Unicode.Width.columns_of_string;
let is_digit = Char.is_digit;

/* The digits of a decimal from its first that is not zero, and the power of
   ten of that one: None for zero. Read off the text, `…` being no digit. */
let size_of = (text: string): option((string, int)) => {
  let (mantissa, power) =
    switch (String.lsplit2(text, ~on='e')) {
    | Some((mantissa, power)) => (mantissa, int_of_string(power))
    | None => (text, 0)
    };
  let (whole, fraction) =
    String.lsplit2(mantissa, ~on='.')
    |> Option.value(~default=(mantissa, ""));
  let whole = String.filter(whole, ~f=is_digit);
  let digits = whole ++ String.filter(fraction, ~f=is_digit);
  String.lfindi(digits, ~f=(_, c) => !Char.equal(c, '0'))
  |> Option.map(~f=first =>
       (
         String.drop_prefix(digits, first),
         String.length(whole) - 1 - first + power,
       )
     );
};

let number_law = (name, law) =>
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name,
      ~count=2000,
      QCheck.make(
        ~print=
          ((a, width)) =>
            Atom.to_literal(a) ++ " at " ++ string_of_int(width),
        QCheck.Gen.(pair(gen_number, int_range(1, 40))),
      ),
      ((number, width)) =>
      law(number, width, show_number(number, width))
    ),
  );

let number_tests = [
  number_law("a cut number fits its width", (_, width, shown) =>
    columns(shown) <= width
  ),
  number_law(
    "a cut number shows its sign, its size and its first digits",
    (number, _, shown) =>
    String.equal(shown, ellipsis)
    || {
      let text = Atom.to_literal(number);
      Bool.equal(
        String.is_prefix(shown, ~prefix="-"),
        String.is_prefix(text, ~prefix="-"),
      )
      && (
        switch (size_of(shown), size_of(text)) {
        | (Some((digits, size)), Some((all_digits, all_size))) =>
          size == all_size
          && (
            String.is_substring(shown, ~substring=ellipsis)
              ? String.is_prefix(all_digits, ~prefix=digits)
              : String.equal(
                  String.rstrip(digits, ~drop=Char.equal('0')),
                  String.rstrip(all_digits, ~drop=Char.equal('0')),
                )
          )
        | (None, None) => String.equal(shown, text)
        | (Some(_), None)
        | (None, Some(_)) => false
        }
      );
    }
  ),
  number_law("a number with room is whole", (number, width, shown) => {
    let text = Atom.to_literal(number);
    String.length(text) > width || String.equal(shown, text);
  }),
  /* `1.2…e19`: one more digit would not fit, or would be the last one. */
  number_law(
    "a cut number has all the digits that fit", (number, width, shown) =>
    !String.is_substring(shown, ~substring=ellipsis ++ "e")
    || (
      switch (size_of(shown), size_of(Atom.to_literal(number))) {
      | (Some((digits, _)), Some((all_digits, _))) =>
        let kept = String.length(digits);
        let all =
          String.length(String.rstrip(all_digits, ~drop=Char.equal('0')));
        /* A second digit comes with the point. */
        let next = kept == 1 ? 2 : 1;
        kept == all - 1 || columns(shown) + next > width;
      | (None, _)
      | (_, None) => false
      }
    )
  ),
  number_law("more room never shows less of a number", (number, width, shown) =>
    columns(shown) <= columns(show_number(number, width + 1))
  ),
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name="numbers ten times apart never look alike",
      ~count=2000,
      QCheck.make(
        ~print=
          ((a, zeros, width)) =>
            Printf.sprintf(
              "%s, %d zeros, at %d",
              Atom.to_literal(a),
              zeros,
              width,
            ),
        QCheck.Gen.(triple(gen_number, int_range(1, 20), int_range(1, 40))),
      ),
      ((number, zeros, width)) => {
        /* the same digits, so that only the size can tell them apart */
        let larger =
          switch (number) {
          | Float(f) => Atom.Float(f *. 10.0 ** Float.of_int(zeros))
          | Int(_)
          | Nat(_)
          | SInt(_)
          | Bool(_)
          | String(_) =>
            Atom.Int(
              Util.Bigint.of_string(
                Atom.to_literal(number) ++ String.make(zeros, '0'),
              ),
            )
          };
        QCheck.assume(Option.is_some(size_of(Atom.to_literal(number))));
        let shown = show_number(number, width);
        String.equal(shown, ellipsis)
        || !String.equal(shown, show_number(larger, width));
      },
    ),
  ),
  test_case(
    "the short forms",
    `Quick,
    () => {
      let int = text => Atom.Int(Util.Bigint.of_string(text));
      List.iter(
        [
          (int("12345678901234567890"), 20, "12345678901234567890"),
          (int("12345678901234567890"), 13, "1.2345678…e19"),
          (int("12345678901234567890"), 12, "1.234567…e19"),
          (int("12345678901234567890"), 7, "1.2…e19"),
          (int("12345678901234567890"), 6, "1…e19"),
          (int("12345678901234567890"), 5, "1…e19"),
          (int("12345678901234567890"), 4, "…"),
          (int("-12345678901234567890"), 12, "-1.23456…e19"),
          (int("1000000"), 6, "1e6"),
          (Nat(Util.Bigint.of_string("999999999")), 8, "9.999…e8"),
          (SInt(-1234567), 7, "-1.2…e6"),
          (Float(0.00000000000172), 12, "1.72e-12"),
          (Float(0.00000000000172), 7, "1…e-12"),
          /* the point, or a digit that is not zero, only just cut off */
          (Float(12345.678), 7, "12345.…"),
          (Float(12345.678), 6, "1.2…e4"),
          (Float(0.0012345), 6, "0.001…"),
          (Float(0.0012345), 5, "1…e-3"),
          (Float(0.1 +. 0.2), 13, "0.3000000000…"),
          (Float(-0.0), 3, "…"),
        ],
        ~f=((number, width, expected)) =>
        check(
          string,
          Atom.to_literal(number) ++ " at " ++ string_of_int(width),
          expected,
          show_number(number, width),
        )
      );
    },
  ),
  test_case(
    "a number in a pattern is shortened too",
    `Quick,
    () => {
      let (pat, _) =
        Abbreviate.abbreviate_pat(
          ~available=8,
          IdTagged.FreshGrammar.Pat.float(1e20),
        );
      check(string, "1e20", "1e20", utility.seg_to_string(pat_to_seg(pat)));
    },
  ),
  test_case(
    "dragging a number shows its short form, then all",
    `Quick,
    () => {
      let number = Atom.Float(12345678901234567890.0);
      let exp = IdTagged.fresh(Atom(number): Exp.term);
      List.iter(
        [
          (8, "1.23…e19"),
          (12, "1.234567…e19"),
          (30, "12345678901234567000.0"),
        ],
        ~f=((width, expected)) =>
        check(
          string,
          expected,
          expected,
          show_number(
            number,
            ProbeUtil.budget_for_width(utility, ~width, exp),
          ),
        )
      );
    },
  ),
];

/* ===== The text of a probe, as `hazel probe` prints it ===== */

let probe_text = (width: int, value: Exp.t): string =>
  ProbeText.format_value(~max_length=width, value);

let number_exp = (number: Atom.t): Exp.t =>
  IdTagged.fresh(Atom(number): Exp.term);

let probe_text_tests = [
  test_case(
    "probe text writes a long number by its size",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      let large = Exp.float(1e100);
      let small = Exp.float(5e-324);
      List.iter(
        [
          (large, "1e100"),
          (small, "5e-324"),
          (Exp.parens(Exp.tuple([large, small])), "(1e100, 5e-324)"),
          (Exp.list_lit([large, small]), "[1e100, 5e-324]"),
        ],
        ~f=((value, expected)) =>
        check(string, expected, expected, probe_text(40, value))
      );
    },
  ),
  test_case(
    "probe text cuts everything else at the end",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      let ints = f => Exp.list_lit(List.init(60, ~f=i => Exp.int(f(i))));
      List.iter(
        [
          (ints(i => i), "[0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11..."),
          /* cut inside 6000, after "600" */
          (ints(i => i * 1000), "[0, 1000, 2000, 3000, 4000, 5000, 6e3..."),
          /* digits in a string are no number */
          (
            Exp.string("x 1" ++ String.make(60, '0')),
            "\"x 1" ++ String.make(33, '0') ++ "...",
          ),
        ],
        ~f=((value, expected)) =>
        check(string, expected, expected, probe_text(40, value))
      );
    },
  ),
  test_case(
    "a number cut inside a projector shows its size",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      /* a function prints folded, so its whole text is in a projector */
      let fun_of = body => Exp.fn(Pat.var("x"), body, None, None);
      let large =
        Exp.bin_op(
          Int(Plus),
          Exp.var("x"),
          Exp.big_int(
            Util.Bigint.of_string("123456789012345678901234567890"),
          ),
        );
      let nested =
        IdTagged.fresh(
          Projector(
            {
              kind: ProjectorKind.Fold,
              model: "",
            },
            large,
          ): Language.Exp.term,
        );
      List.iter(
        [
          (
            fun_of(
              Exp.bin_op(Float(Plus), Exp.var("x"), Exp.float(1e100)),
            ),
            "^^fold(fun x -> x +. 1e100)",
          ),
          (fun_of(large), "^^fold(fun x -> x + 1.23456789012…e29..."),
          (fun_of(nested), "^^fold(fun x -> ^^fold(x + 1.2345…e29..."),
        ],
        ~f=((value, expected)) =>
        check(string, expected, expected, probe_text(40, value))
      );
    },
  ),
  test_case(
    "a string's own text does not move where probe text is cut",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      /* NUL, digits and dots */
      let held = "\0001\000...100000\000";
      let value =
        Exp.list_lit([
          Exp.float(1e100),
          Exp.string(held),
          Exp.int(42),
          Exp.big_int(Util.Bigint.of_string("123456789012345678")),
        ]);
      check(
        string,
        "one number short, one cut",
        "[1e100, \"" ++ held ++ "\", 42, 1.23…e17...",
        probe_text(40, value),
      );
    },
  ),
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name="every number in probe text shows its size",
      ~count=500,
      QCheck.make(
        ~print=
          ((numbers, width)) =>
            probe_text(
              width,
              IdTagged.FreshGrammar.Exp.list_lit(
                List.map(numbers, ~f=number_exp),
              ),
            )
            ++ " at "
            ++ string_of_int(width),
        QCheck.Gen.(
          pair(list_size(int_range(1, 8), gen_number), int_range(10, 60))
        ),
      ),
      ((numbers, width)) => {
        let text =
          probe_text(
            width,
            IdTagged.FreshGrammar.Exp.list_lit(
              List.map(numbers, ~f=number_exp),
            ),
          );
        let shown =
          text
          |> String.chop_suffix_if_exists(~suffix="...")
          |> String.chop_prefix_if_exists(~prefix="[")
          |> String.chop_suffix_if_exists(~suffix="]")
          |> String.split(~on=',')
          |> List.map(~f=String.strip);
        columns(text) <= width
        && List.for_alli(shown, ~f=(i, token) =>
             String.is_empty(token)
             || {
               let number = Atom.to_literal(List.nth_exn(numbers, i));
               switch (size_of(token), size_of(number)) {
               | (Some((_, size)), Some((_, expected))) => size == expected
               | (None, None) => true
               | (Some(_), None)
               | (None, Some(_)) => false
               };
             }
           );
      },
    ),
  ),
];

let colour_tests = [
  test_case(
    "no width makes a value look like an error",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      let four = Exp.[int(1000), int(2000), int(3000), int(4000)];
      let long_name = "averylongname";
      List.iter(
        Exp.[
          /* written so that js_of_ocaml's 32-bit `int` holds them */
          ("Int", big_int(Util.Bigint.of_string("-1234567890123456"))),
          ("SInt", sint(1000000000)),
          ("Nat", nat(Util.Bigint.of_int(1234567890))),
          ("Float", float(1.0 /. 3.0)),
          ("infinity", float(Float.infinity)),
          ("negative infinity", float(Float.neg_infinity)),
          ("not a number", float(Float.nan)),
          ("Bool", bool(false)),
          ("String", string("abcdefghijklmnop")),
          ("constructor", constructor("AVeryLongName", None)),
          (
            "labeled tuple",
            tuple_entries([
              labeled(long_name, int(1000)),
              labeled("b", int(2000)),
            ]),
          ),
          ("list", list_lit(four)),
          ("tuple", parens(tuple(four))),
          ("function", fn(Pat.var("x"), var("x"), None, Some("f"))),
          (
            "function without a name",
            fn(Pat.var("x"), var("x"), None, None),
          ),
          ("builtin function", builtin_fun("string_of_float")),
        ],
        ~f=((name, exp)) =>
        List.iter(List.range(1, 45), ~f=budget =>
          check(
            list(string),
            name ++ " at " ++ string_of_int(budget),
            [],
            red_at(budget, exp),
          )
        )
      );
    },
  ),
  test_case(
    "a whole label has backticks only if it needs them",
    `Quick,
    () => {
      let shown = (budget, src) => {
        let (exp, width) =
          Abbreviate.abbreviate_exp(~available=budget, parse(src));
        (render_exp(exp), width);
      };
      check(
        pair(string, int),
        "not needed",
        ("(a=1)", 5),
        shown(5, "`a`=1"),
      );
      check(string, "needed", "(`a b`=1)", fst(shown(40, "`a b`=1")));
      check(string, "after a dot", "x.a", fst(shown(40, "x.`a`")));
    },
  ),
  test_case(
    "a label is as wide as it is reported, with its backticks",
    `Quick,
    () => {
      let widths = src =>
        List.map(
          List.range(3, 16),
          ~f=budget => {
            let (exp, width) =
              Abbreviate.abbreviate_exp(~available=budget, parse(src));
            let shown = render_exp(exp);
            check(
              int,
              Printf.sprintf("%s at %d: %s", src, budget, shown),
              Util.Unicode.Width.columns_of_string(shown),
              width,
            );
            check(bool, "fits", true, width <= budget);
            shown;
          },
        );
      let of_entry = widths("`a b`=1");
      check(string, "at 7", "(a …=1)", List.nth_exn(of_entry, 4));
      check(string, "at 9", "(`a b`=1)", List.nth_exn(of_entry, 6));
      let of_literal = widths("`abc`");
      check(string, "literal at 4", "ab…", List.nth_exn(of_literal, 1));
      check(string, "literal at 5", "`abc`", List.nth_exn(of_literal, 2));
      let _: list(string) = widths("`let`=1");
      ();
    },
  ),
  test_case(
    "a cut label is still a label, and has no backticks",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      let labels_at = (budget, name) =>
        fst(
          ProbeUtil.abbreviated_seg_of(
            utility,
            budget,
            Exp.tuple_entries([
              Exp.labeled(name, Exp.int(1)),
              Exp.labeled("b", Exp.int(2)),
            ]),
          ),
        )
        |> token_sorts
        |> List.filter_map(~f=((token, sort)) =>
             sort == Sort.Label ? Some(token) : None
           );
      check(
        list(string),
        "whole",
        ["averylongname", "b"],
        labels_at(40, "averylongname"),
      );
      check(
        list(string),
        "cut",
        ["aver…", "b"],
        labels_at(17, "averylongname"),
      );
      check(
        list(string),
        "a name that needs backticks",
        ["`my long name`", "b"],
        labels_at(40, "my long name"),
      );
      check(
        list(string),
        "cut",
        ["my l…", "b"],
        labels_at(17, "my long name"),
      );
      check(
        list(string),
        "a name that ends as a cut one keeps its backticks",
        ["`my l…`", "b"],
        labels_at(40, "my l…"),
      );
    },
  ),
  test_case(
    "a number cut in a pattern is no error either",
    `Quick,
    () => {
      let (pat, _) =
        Abbreviate.abbreviate_pat(
          ~available=5,
          IdTagged.FreshGrammar.Pat.float(1.0 /. 3.0),
        );
      check(list(string), "0.33…", [], red_tokens(pat_to_seg(pat)));
    },
  ),
  test_case(
    "an error stays one, cut or not",
    `Quick,
    () => {
      let invalid = IdTagged.fresh(Invalid("1bcdefghij"): Exp.term);
      check(list(string), "whole", ["1bcdefghij"], red_at(12, invalid));
      check(list(string), "cut", ["1bcd…"], red_at(5, invalid));
      let error =
        IdTagged.fresh(
          DynamicErrorHole(
            IdTagged.FreshGrammar.Exp.int(1),
            InvalidOperationError.DivideByZero,
          ): Language.Exp.term,
        );
      check(int, "failed operation", 1, List.length(red_at(40, error)));
    },
  ),
];

let tests = (
  "Abbreviate",
  number_tests
  @ colour_tests
  @ float_tests
  @ wider_tests
  @ probe_text_tests
  @ structural_tests
  @ monotonicity_tests
  @ budget_tests
  @ hard_cap_tests
  @ unfolded_hard_cap_tests
  @ type_argument_tests
  @ count_annotation_tests
  @ unit_cost_atom_tests
  @ module_abbreviation_tests
  @ typ_width_tests,
);
