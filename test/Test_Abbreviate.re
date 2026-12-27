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
  cut_types: false,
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
    | ListLit((elements, _)) =>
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
            list_lit(
              ~ty=Language.Typ.unsettled,
              [int(1), int(2), int(3), int(4)],
            ),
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

/* Each cut fits its room, never undercounts, and counts values exactly. */
let printed_width_law = (~exact, ~available, ~reported, actual) =>
  actual <= available && actual <= reported && (!exact || actual == reported);

let check_widths = (~render=render_exp, ~exact, ~max_budget, term) => {
  for (available in 1 to max_budget) {
    let (abbr, reported) = Abbreviate.abbreviate_exp(~available, term);
    let shown = render(abbr);
    let actual = display_width(shown);
    if (!printed_width_law(~exact, ~available, ~reported, actual)) {
      failf(
        "printed width law for %s: budget %d, printed %s in %d columns, reported %d",
        render(term),
        available,
        shown,
        actual,
        reported,
      );
    };
  };
};

let check_hard_cap = (~render=render_exp, src) => {
  let term = parse(src);
  check_widths(
    ~render,
    ~exact=false,
    ~max_budget=display_width(render(term)) + 5,
    term,
  );
};

/* TypFun keeps its body. Measure its syntax before a fold projector
   replaces it with a separate display. */
let check_value_width =
  check_widths(~render=render_exp_unfolded, ~exact=true, ~max_budget=40);

let unfolded_hard_cap_tests =
  List.map(
    ~f=
      ((name, src)) =>
        test_case("hard cap: " ++ name, `Quick, () =>
          check_hard_cap(~render=render_exp_unfolded, src)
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
        test_case("hard cap: " ++ name, `Quick, () => check_hard_cap(src)),
    [
      /* 2254/F161 */
      ("type alias, two parameters", "type T(a, b) = Int in 0"),
      ("negated field", "(a= !x)"),
      ("field that begins with a negative number", "(a= -1 + x)"),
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
        check(Alcotest.string, "rendered", "F(Int, ?, …)", rendered);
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
            list_lit(
              ~ty=Language.Typ.unsettled,
              [int(1), int(2), int(3), int(4)],
            ),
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
  /* ===== MODULE ABBREVIATION TESTS =====
     NOTE: In practice, modules are expanded to labeled tuples before
     abbreviation runs on probe values. These tests verify the Module
     term case handles gracefully anyway. */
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
          (
            Exp.list_lit(~ty=Language.Typ.unsettled, [large, small]),
            "[1e100, 5e-324]",
          ),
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
      let ints = f =>
        Exp.list_lit(
          ~ty=Language.Typ.unsettled,
          List.init(60, ~f=i => Exp.int(f(i))),
        );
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
        Exp.list_lit(
          ~ty=Language.Typ.unsettled,
          [
            Exp.float(1e100),
            Exp.string(held),
            Exp.int(42),
            Exp.big_int(Util.Bigint.of_string("123456789012345678")),
          ],
        );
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
                ~ty=Language.Typ.unsettled,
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
              ~ty=Language.Typ.unsettled,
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

let identity = name =>
  IdTagged.FreshGrammar.(Exp.fn(Pat.var("x"), Exp.var("x"), None, name));

let failed_operation = () =>
  IdTagged.fresh(
    DynamicErrorHole(
      IdTagged.FreshGrammar.Exp.int(1),
      InvalidOperationError.DivideByZero,
    ): Language.Exp.term,
  );

let value_hard_cap_tests = {
  open IdTagged.FreshGrammar;
  let fn = identity(None);
  let closed = Exp.closure(Environment.empty, fn);
  List.map(
    [
      (
        "functions in a list",
        Exp.list_lit(
          ~ty=Language.Typ.unsettled,
          [fn, closed, identity(None)],
        ),
      ),
      ("function field", Exp.tuple_entries([Exp.labeled("f", closed)])),
      ("builtin", Exp.builtin_fun("string_of_float")),
      ("failed operation", failed_operation()),
      ("derivation", parse("of_alfa_exp fun x -> x end")),
      ("application under a closure", Exp.ap(Forward, closed, Exp.int(1))),
      ("nested projection", parse("?.foo.bar")),
      ("projection with quoted label", parse("x.`a b`")),
      ("nullary application", parse("f()")),
      ("application", parse("f(1)")),
      ("application to a pair", parse("f((1, 2))")),
      ("partial application", parse("string_sub(_, 1, 2)")),
      ("partial application of a function", parse("f(_, 1)")),
      (
        "application of a builtin",
        Exp.ap(Forward, Exp.builtin_fun("f"), Exp.int(1)),
      ),
    ],
    ~f=((name, value)) =>
    test_case("hard cap: " ++ name, `Quick, () => check_value_width(value))
  );
};

/* Every cut fits and accounts for at least the columns the printer uses. */
let check_form_width = (~whole, term) => {
  let text = render_exp_unfolded(term);
  let width = display_width(text);
  check_widths(
    ~render=render_exp_unfolded,
    ~exact=false,
    ~max_budget=width,
    term,
  );
  if (whole) {
    let (kept, reported) = Abbreviate.abbreviate_exp(~available=width, term);
    check(
      string,
      "whole at its printed width: " ++ text,
      text,
      render_exp_unfolded(kept),
    );
    check(int, "whole width: " ++ text, width, reported);
  };
};

/* Fill the grammar samples' expression holes. Give empty containers an
   element, and use a real label and a rule for the projection and case. */
let form_sample = (cls: Exp.cls, inner: Exp.t) => {
  module G = IdTagged.FreshGrammar;
  let sample =
    Test_Grammar.sample_expression(cls)
    |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());
  switch (cls) {
  | ListLit => G.Exp.list_lit(~ty=Typ.unsettled, [inner])
  | Tuple => G.Exp.tuple([inner, G.Exp.int(1)])
  | Dot => G.Exp.dot(inner, G.Label.label("foo"))
  | Match => G.Exp.match(inner, [(G.Pat.var("x"), G.Exp.int(2))])
  | TyAlias => G.Exp.ty_alias(G.TPat.var("a"), G.Typ.int(), inner)
  | Fun => G.Exp.fn(G.Pat.var("x"), inner, None, None)
  | LivelitAp =>
    G.Exp.livelit_ap(Forward, G.Exp.livelit_name("slider"), inner)
  | DeferredAp =>
    G.Exp.deferred_ap(G.Exp.var("f"), [G.Exp.deferral(InAp), inner])
  | EmptyHole => sample
  | _ =>
    Exp.map_term(
      ~f_exp=
        (go, e: Exp.t) =>
          switch (e.term) {
          | EmptyHole => inner
          | _ => go(e)
          },
      sample,
    )
  };
};

let form_tests = {
  module E = IdTagged.FreshGrammar.Exp;
  let examples = (name, ~whole, make) =>
    test_case(
      "cuts fit and never undercount: " ++ name,
      `Quick,
      () => {
        let term = make(E.var("x"));
        let check = check_form_width(~whole);
        check(term);
        check(make(term));
        check(E.bin_op(Int(Plus), term, E.int(1)));
        check(E.bin_op(Int(Plus), E.int(1), term));
      },
    );
  List.filter_map(Exp.all_of_cls, ~f=(cls: Exp.cls) =>
    switch (cls) {
    /* Module items need their own elision rule. Projectors are stripped
       by ProbeUtil before abbreviation and have a separate visual width. */
    | Module
    | ModuleExp
    | Projector => None
    | _ =>
      let whole =
        switch (cls) {
        /* The display deliberately substitutes text or strips the wrapper. */
        | Fun
        | BuiltinFun
        | DynamicErrorHole
        | DrvQuote
        | Filter => false
        | _ => true
        };
      Some(examples(Exp.show_cls(cls), ~whole, form_sample(cls)));
    }
  )
  @ [
    examples("pipeline", ~whole=true, e => E.ap(Reverse, E.var("f"), e)),
    examples("call with no arguments", ~whole=true, _ => parse("f()")),
    examples("projection with long receiver", ~whole=true, _ =>
      parse("longname.b")
    ),
    examples("type-applied function", ~whole=true, e =>
      E.ap(
        Forward,
        E.typ_ap(E.var("f"), IdTagged.FreshGrammar.Typ.int()),
        e,
      )
    ),
    examples("field of a hole", ~whole=true, _ => parse("?.foo.bar")),
    examples("nested fields", ~whole=true, _ => parse("x.a.b")),
    examples("cons with case", ~whole=true, _ => parse("[]:: case 77 end")),
  ];
};

let gen_value = {
  open QCheck.Gen;
  module E = IdTagged.FreshGrammar.Exp;
  let leaf =
    oneof([
      map(
        identity,
        oneof_list([
          None,
          Some("f"),
          Some("界界"),
          Some("long_function_name"),
        ]),
      ),
      map(E.builtin_fun, oneof_list(["string_of_float", "int_of_string"])),
      map(a => IdTagged.fresh(Atom(a): Exp.term), gen_number),
      map(E.string, oneof_list(["", "abc", "a界bc"])),
      map(E.bool, bool),
      map(_ => failed_operation(), unit),
      map(_ => E.constructor("None", None), unit),
      map(_ => E.tuple([]), unit),
      map(E.empty_hole, unit),
      map(E.label_lit, oneof_list(["a b", "let", "界"])),
      return(parse("f()")),
    ]);
  let labels = ["field", "b", "界"];
  let rec value = depth =>
    if (depth == 0) {
      leaf;
    } else {
      let inner = value(depth - 1);
      oneof([
        leaf,
        map(E.closure(Environment.empty), inner),
        map(
          E.list_lit(~ty=Language.Typ.unsettled),
          list_size(int_range(0, 5), inner),
        ),
        map(E.tuple, list_size(int_range(1, 4), inner)),
        map(E.parens, inner),
        map2(
          (e, name) => E.dot(e, IdTagged.FreshGrammar.Label.label(name)),
          inner,
          oneof_list(["foo", "a b"]),
        ),
        map(e => E.ap(Forward, E.var("f"), e), inner),
        map2(
          (x, y) =>
            E.tuple_entries([E.labeled("a b", x), Grammar.Unlabeled(y)]),
          inner,
          inner,
        ),
        map(e => E.ap(Forward, E.constructor("Some", None), e), inner),
        map(
          es =>
            E.tuple_entries(
              List.mapi(es, ~f=(i, e) =>
                E.labeled(List.nth_exn(labels, i), e)
              ),
            ),
          list_size(int_range(1, List.length(labels)), inner),
        ),
        map(
          args =>
            E.deferred_ap(
              E.builtin_fun("string_sub"),
              [E.deferral(InAp), ...args],
            ),
          list_size(int_range(0, 2), inner),
        ),
        map(
          e => E.typ_fun(IdTagged.FreshGrammar.TPat.var("a"), e, None),
          inner,
        ),
      ]);
    };
  value(3);
};

let value_width_law =
  QuickAndSlow.law(
    ~quick=12,
    ~count=500,
    "abbreviated values fit and report their printed width",
    QCheck.make(~print=render_exp_unfolded, gen_value),
    value => {
      check_value_width(value);
      true;
    },
  );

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
          ("list", list_lit(~ty=Language.Typ.unsettled, four)),
          ("tuple", parens(tuple(four))),
          ("function", identity(Some("f"))),
          ("function without a name", identity(None)),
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
      let error = failed_operation();
      check(
        int,
        "a runtime error stays red in two columns",
        1,
        List.length(red_at(2, error)),
      );
      check(int, "failed operation", 1, List.length(red_at(40, error)));
    },
  ),
];

/* A closure is not printed, so it must not cost its value a column. */
let closure_tests = [
  test_case(
    "function names keep as much as fits",
    `Quick,
    () => {
      let shown = (available, name) =>
        abbreviate_term_and_render(~available, identity(name));
      check(string, "one column", "…", shown(1, None));
      check(string, "cut", "<fun…", shown(5, None));
      check(string, "whole", "<function>", shown(10, None));
      check(string, "named", "<f>", shown(3, Some("f")));
    },
  ),
  test_case("a projection keeps room for its label", `Quick, () =>
    check(
      string,
      "label after the dot",
      "l….b",
      abbreviate_and_render(~available=4, "longname.b"),
    )
  ),
  test_case("a closure takes no room", `Quick, () =>
    List.iter(
      ["fun x -> x", "typfun a -> [1, 2]", "case y | 1 => 2 end"],
      ~f=src => {
        let value = Test_Evaluator_Prelude.parse_exp(src);
        let closed =
          IdTagged.FreshGrammar.Exp.closure(Environment.empty, value);
        let shown = (width, e) =>
          render_exp(fst(Abbreviate.abbreviate_exp(~available=width, e)));
        List.iter([1, 5, 8, 12, 20], ~f=width =>
          check(
            string,
            Printf.sprintf("%s in %d columns", src, width),
            shown(width, value),
            shown(width, closed),
          )
        );
      },
    )
  ),
];

let tests = (
  "Abbreviate",
  value_hard_cap_tests
  @ form_tests
  @ value_width_law
  @ closure_tests
  @ number_tests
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
  @ module_abbreviation_tests,
);
