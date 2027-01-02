open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let ellipsis = "…";

/* Display columns, as ProbeUtil.len_seg measures a rendering: a wide
   glyph such as `界` takes two. */
let display_width = Util.Unicode.Width.columns_of_string;

/* Also exercise recorded source spellings and folded functions. */
let abbrev_settings: ExpToSegment.Settings.t = {
  ...
    ProjectorInfo.seg_settings(~inline=true, ~show_implicit_quantifiers=true),
  use_literal_lexemes: true,
  fold_fn_bodies: `Fold,
  cut_types: false,
};

let exp_to_seg =
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=abbrev_settings,
  );
let pat_to_seg = (pat: Pat.t): Segment.t =>
  ExpToSegment.any_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=abbrev_settings,
    Pat(pat),
  );
let seg_to_str = Printer.of_segment(~holes="?");

let measure = any => {
  let seg =
    ExpToSegment.any_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=abbrev_settings,
      any,
    );
  (seg, display_width(seg_to_str(seg)));
};
let abbreviate_exp = (~available, e) => {
  let (x, _, w) =
    Abbreviate.abbreviate_exp(~render=e => measure(Exp(e)), ~available, e);
  (x, w);
};
let abbreviate_pat = Abbreviate.abbreviate_pat(~render=p => measure(Pat(p)));
let abbreviate_typ = Abbreviate.abbreviate_typ(~render=t => measure(Typ(t)));

/* Render an expression to string using the same pipeline as ProbeProj */
let render_exp = (exp: Exp.t): string => {
  exp |> exp_to_seg |> seg_to_str;
};

/* As [render_exp], with functions written out rather than folded. */
let render_exp_unfolded = (exp: Exp.t): string =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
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
  let (abbreviated, _length) = abbreviate_exp(~available, term);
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

/* Sweeping the budget from 0 to the full width, what is shown fits and never
   gets narrower. (At 0 the mark still takes its one column.) */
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
      if (len > max(1, budget)) {
        failf("%s: %s is shown in %d columns", name, rendered, budget);
      };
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
  let (abbreviated: Exp.t, _length: int) = abbreviate_exp(~available, exp);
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

/* Keep a short record and the ten-element list in quick tests. A sweep
   over all widths of a longer source prints hundreds of candidates. */
let sweep_speed = src => String.length(src) > 40 ? `Slow : `Quick;

let monotonicity_tests =
  List.map(
    ~f=
      ((name, src)) =>
        test_case("monotonicity: " ++ name, sweep_speed(src), () =>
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
      ("list of record", "[(a=A, b=B, c=2)]"),
      (
        "list of record with long names",
        "[(crop=Moonmelon, quality=Bronze, quantity=2)]",
      ),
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
      /* Two fields and the count, `(…=…, …=…, …+1)`, take 15. */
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
      /* All three fit, without a count. */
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
    "a field gets the room that the ones before it did not need", `Quick, () =>
    check(
      string,
      "34 columns",
      {|(id=1, name="Alexandria the Gre…")|},
      abbreviate_and_render(
        ~available=34,
        {|(id=1, name="Alexandria the Great")|},
      ),
    )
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

/* ===== Forms that no other sweep or law has: the width never exceeds the budget ===== */

let check_hard_cap = (~render=render_exp, name: string, src: string): unit => {
  /* Parsed once: the sweep varies only the budget */
  let term = parse(src);
  let max_budget = display_width(render(term)) + 5;
  let violation = ref(None);
  let rec sweep = (budget: int): unit =>
    if (budget > max_budget) {
      ();
    } else {
      let rendered = render(fst(abbreviate_exp(~available=budget, term)));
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
        test_case("hard cap: " ++ name, sweep_speed(src), () =>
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
        test_case("hard cap: " ++ name, sweep_speed(src), () =>
          check_hard_cap(name, src)
        ),
    [
      /* 2254/F161 */
      ("type alias, two parameters", "type T(a, b) = Int in 0"),
      ("type alias, long parts", "type Long(first) = [String] in 12345"),
    ],
  );

/* ===== Grouped type argument tests ===== */

/* Check the entire application, including the printer's separators. */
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
    ExpToSegment.any_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=abbrev_settings,
      Typ(t),
    )
    |> seg_to_str;
  let abbreviated = (~available: int): string =>
    render(fst(abbreviate_typ(~available, typ())));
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
        check(Alcotest.string, "rendered", "F(Int, …, …)", rendered);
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
    "the count is exactly the unseen tail, also after resizing",
    `Quick,
    () => {
      module E = IdTagged.FreshGrammar.Exp;
      let items = List.init(10000, ~f=E.int);
      let value = E.list_lit(~ty=Typ.unsettled, items);
      let at = available => abbreviate_term_and_render(~available, value);
      check(string, "first item before the count", "[0, …]", at(9));
      let row = E.tuple_entries([E.labeled("id", E.int(0))]);
      let rows = E.list_lit(~ty=Typ.unsettled, List.init(10000, ~f=_ => row));
      check(
        string,
        "all omitted",
        "[…+10000]",
        abbreviate_term_and_render(~available=9, rows),
      );
      check(string, "first four", "[0, 1, 2, 3, …+9996]", at(20));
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
          (4, "…"),
          (5, "{ … }"),
          (6, "{ … }"),
          (14, "{ … }"),
          (17, "{ let x0 = 0; … }"),
          (20, "{ let x0 = 0; … }"),
          (30, "{ let x0 = 0; let x1 = 1; … }"),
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
          QuickAndSlow.is_quick_run
            ? [1, 4, 12, 16, 35, 60, 99] : List.range(1, 100),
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
      check(string, "only the mark", ellipsis, render_exp(abbreviated));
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
      check(string, "only the mark", ellipsis, render_exp(abbreviated));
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
       ~ctx=ExpToSegment.in_scope_everywhere,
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
          abbreviate_pat(~available, IdTagged.FreshGrammar.Pat.float(f));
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

let count_renders = renders => {
  ...utility,
  exp_to_seg: (~inline, exp) => {
    incr(renders);
    utility.exp_to_seg(~inline, exp);
  },
};
/* Use evaluated tuples. Parsing a record here adds Parens and exercises
   a different search from the one used for a list of samples. */
module E = IdTagged.FreshGrammar.Exp;
let values = xs => E.list_lit(~ty=Typ.unsettled, xs);
let displayed = (width, x) =>
  fst(ProbeUtil.abbreviated_seg_of(utility, width, x))
  |> utility.seg_to_string;
let long_name = E.string("Alexandria the Great");
let field_search_tests = {
  let row = (name, n) =>
    E.tuple_entries([E.labeled("name", name), E.labeled("id", E.int(n))]);
  let rows = values([row(long_name, 0), row(E.string("Bob"), 1)]);
  let strings = (a, b) =>
    E.tuple_entries([E.labeled("a", a), E.labeled("b", E.string(b))]);
  let fields = (count, long) =>
    E.tuple_entries(
      List.init(count, ~f=i =>
        E.labeled(
          String.of_char(Char.of_int_exn(97 + i)),
          i == long ? long_name : E.int(i + (long == 0 ? 0 : 1)),
        )
      ),
    );
  let contains = (name, width, x, substring) =>
    test_case(
      name,
      `Quick,
      () => {
        let shown = displayed(width, x);
        check(bool, shown, true, String.is_substring(shown, ~substring));
      },
    );
  [
    contains("a list opens the first record", 30, rows, "Al"),
    contains("a narrow list opens the first record", 15, rows, "="),
    contains(
      "a short last string does not hide the first field",
      30,
      values([strings(long_name, "x"), strings(E.string("Bob"), "y")]),
      "Alex",
    ),
    contains(
      "a narrow list keeps the leading id",
      16,
      values(
        List.init(2, ~f=i =>
          E.tuple_entries([
            E.labeled("id", E.int(i)),
            E.labeled("name", E.string(i == 0 ? "Alexandria" : "Bob")),
          ])
        ),
      ),
      "id=0",
    ),
    contains("nine fields still share space", 30, fields(9, 0), "e=4"),
    contains("a long second field is opened", 25, fields(9, 1), "b="),
  ];
};
let prefix_tests = {
  let uneven = (first, second, rest) =>
    values([first, second, ...List.init(98, ~f=_ => rest())]);
  let prefix = (name, width, x, expected) =>
    test_case(name, `Quick, () =>
      check(string, name, expected, displayed(width, x))
    );
  let big = "1234567890123456789012345678";
  let text = String.make(26, 'b');
  [
    prefix(
      "short strings after a long one",
      60,
      uneven(E.string("a"), E.string(text), () => E.string("c")),
      {|["a", "|} ++ text ++ {|", "c", "c", "c", …+95]|},
    ),
    prefix(
      "short numbers after a long one",
      50,
      uneven(E.int(1), E.big_int(Util.Bigint.of_string(big)), () =>
        E.int(1)
      ),
      "[1, " ++ big ++ ", 1, 1, 1, …+95]",
    ),
    prefix(
      "two strings can show a final prefix",
      25,
      values([E.string("Alexandria"), E.string("Alexandria")]),
      {|["Alexandria", "Alexan…"]|},
    ),
    test_case("cutting a list leaves its hidden type unknown", `Quick, () =>
      switch (
        fst(ProbeUtil.abbreviate(utility, 8, AtOnce.exp("[100, 200, 300]"))).
          term
      ) {
      | ListLit((_, { term: Unknown(_), _ })) => ()
      | _ => fail("expected a list with an unknown element type")
      }
    ),
  ];
};

let wider_tests = [
  test_case("the last string can show more than a count", `Quick, () =>
    check(
      string,
      "a prefix in the last slot",
      {|["Alexandria", "Alexandria", "Alexand…"]|},
      abbreviate_and_render(
        ~available=40,
        {|["Alexandria", "Alexandria", "Alexandria"]|},
      ),
    )
  ),
  test_case("a tail count makes way for the first item", `Quick, () =>
    List.iter(
      [
        (10, "[Some(1), None]", "[S…(1), …]"),
        (9, "[Some(1), None]", "[…(1), …]"),
        (8, {|["a", "Alexandria"]|}, {|["a", …]|}),
      ],
      ~f=((available, text, expected)) =>
      check(string, text, expected, abbreviate_and_render(~available, text))
    )
  ),
  test_case("a short list shows whole items first", `Quick, () =>
    List.iter(
      [
        (12, "[S…(1), …+3]"),
        (14, "[Some(1), …+3]"),
        (20, "[Some(1), None, …+2]"),
      ],
      ~f=((available, shown)) =>
      check(
        string,
        sprintf("%d columns", available),
        shown,
        abbreviate_and_render(~available, "[Some(1), None, Some(3), None]"),
      )
    )
  ),
  test_case(
    "a field left out gets what the later ones did not use", `Quick, () =>
    check(
      string,
      "15 columns",
      "(name=42, f1=…)",
      abbreviate_and_render(~available=15, "(name=42, f1=100000)"),
    )
  ),
  test_case(
    "a cut tuple spends unused room like a cut list",
    `Quick,
    () => {
      let list_shown =
        abbreviate_and_render(
          ~available=30,
          "(a=[1, 2, 3, 4, 5, 6, 7, 8], b=1)",
        );
      let tuple_shown =
        abbreviate_and_render(
          ~available=30,
          "(a=(1, 2, 3, 4, 5, 6, 7, 8), b=1)",
        );
      check(
        int,
        "same width as cut list: " ++ tuple_shown ++ " vs " ++ list_shown,
        display_width(list_shown),
        display_width(tuple_shown),
      );
      check(
        string,
        "tuple fills 29 of 30 columns",
        "(a=(1, 2, 3, 4, 5, …+3), b=1)",
        tuple_shown,
      );
      check_monotonicity(
        "cut tuple retry",
        "(a=(1, 2, 3, 4, 5, 6, 7, 8), b=1)",
      );
    },
  ),
  test_case("each type parameter left out has a mark", `Quick, () =>
    check(
      string,
      "22 columns",
      "typfun a, b, c, … -> 1",
      displayed(22, parse("typfun a, b, c, long -> 1")),
    )
  ),
  test_case(
    "a negative number keeps its parentheses",
    `Quick,
    () => {
      let selection =
        IdTagged.FreshGrammar.(Exp.dot(Exp.int(-7), Label.label("a")));
      let shown = width =>
        fst(ProbeUtil.abbreviated_seg_of(utility, width, selection))
        |> utility.seg_to_string;
      check(string, "whole", "(-7).a", shown(6));
      check(string, "cut", "….a", shown(5));
    },
  ),
  test_case(
    "an unfinished record keeps the start of the next field",
    `Quick,
    () => {
      module E = IdTagged.FreshGrammar.Exp;
      let list = n =>
        E.list_lit(
          ~ty=Typ.unsettled,
          List.init(n, ~f=i =>
            E.tuple_entries([
              E.labeled("id", E.int(i)),
              E.labeled("name", E.string("Alexandria")),
            ])
          ),
        );
      let at = (n, w) =>
        fst(ProbeUtil.abbreviated_seg_of(utility, w, list(n)))
        |> utility.seg_to_string;
      check(string, "short", {|[(id=0, name="Alexand…"), …+2]|}, at(3, 30));
      check(
        string,
        "long",
        {|[(id=0, name="Alexandr…"), …+399]|},
        at(400, 33),
      );
    },
  ),
  test_case(
    "stepping wider crosses a dip between two record layouts",
    `Quick,
    () => {
      /* At 14 the number fits. At 15 the string can displace it and
         leave space unused. Check the resize action, not a specific cut. */
      module E = IdTagged.FreshGrammar.Exp;
      let record =
        E.tuple_entries([
          E.labeled("ab", E.string("x")),
          E.labeled("b", E.int(1234)),
        ]);
      let width = b => snd(ProbeUtil.abbreviated_seg_of(utility, b, record));
      let next = ProbeUtil.wider_budget(utility, ~budget=14, record);
      check(bool, "wider", true, width(next) > width(14));
      check(
        bool,
        "previous budget still fits",
        true,
        width(next - 1) <= width(14),
      );
    },
  ),
  test_case(
    "a wide list keeps whole records without a print per field",
    `Quick,
    () => {
      module E = IdTagged.FreshGrammar.Exp;
      let renders = ref(0);
      let rows =
        List.init(400, ~f=i =>
          E.tuple_entries([
            E.labeled("id", E.int(i)),
            E.labeled("name", E.string("Alexandria")),
          ])
        );
      let (s, _) =
        ProbeUtil.abbreviated_seg_of(
          count_renders(renders),
          160,
          E.list_lit(~ty=Typ.unsettled, rows),
        );
      let text = utility.seg_to_string(s);
      check(
        bool,
        text,
        true,
        String.is_substring(text, ~substring={|id=4, name="Alexandria"|}),
      );
      check(bool, "at most five prints", true, renders^ <= 5);
    },
  ),
  test_case(
    "stepping wider bisects a long plateau",
    `Quick,
    () => {
      let renders = ref(0);
      let counting = count_renders(renders);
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
        abbreviate_pat(~available=8, IdTagged.FreshGrammar.Pat.float(1e20));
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

let colours = (speed, name, widths) =>
  test_case(
    name,
    speed,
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
          ("function", fn(Pat.var("x"), var("x"), None, Some("f"))),
          (
            "function without a name",
            fn(Pat.var("x"), var("x"), None, None),
          ),
          ("builtin function", builtin_fun(Convert(StringOfFloat))),
        ],
        ~f=((name, exp)) =>
        List.iter(widths, ~f=budget =>
          check(
            list(string),
            name ++ " at " ++ string_of_int(budget),
            [],
            red_at(budget, exp),
          )
        )
      );
    },
  );

let colour_tests = [
  colours(
    `Quick,
    "a cut value keeps its colour",
    [1, 2, 3, 5, 8, 12, 17, 40],
  ),
  colours(
    `Slow,
    "no width makes a value look like an error",
    List.range(1, 45),
  ),
  test_case(
    "a cut module name shows that it is cut",
    `Quick,
    () => {
      let src = "{ module VeryLongModuleName = 1 }";
      check(
        string,
        "at 20",
        "{ module … = 1 }",
        abbreviate_and_render(~available=20, src),
      );
    },
  ),
  test_case(
    "a whole label has backticks only if it needs them",
    `Quick,
    () => {
      let shown = (budget, src) => {
        let (exp, width) = abbreviate_exp(~available=budget, parse(src));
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
              abbreviate_exp(~available=budget, parse(src));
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
        ["averylo…", "b"],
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
        ["my long…", "b"],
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
        abbreviate_pat(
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

/* Atoms whose text reads back as themselves. [display_atom] adds every kind of
   number. */
let source_atom = {
  QCheck.Gen.(
    oneof([
      map(
        s => E.string(s),
        oneof_list(["a", "blue", "Alexandria", "界面", "the quick brown fox"]),
      ),
      map(
        n => E.int(n),
        oneof_list([1, 42, 400, 123456789, (-7), (-4200)]),
      ),
      map(b => E.bool(b), bool),
      map(n => E.float(Float.of_int(n) /. 4.0), int_range(1, 100)),
    ])
  );
};
let display_atom =
  QCheck.Gen.(oneof([source_atom, map(a => E.basic(a), gen_number)]));
let record_of = (~max_fields=12, atom) => {
  QCheck.Gen.(
    map2(
      (label, xs) =>
        E.tuple_entries(
          List.mapi(xs, ~f=(i, x) =>
            E.labeled(i == 0 ? label : "f" ++ string_of_int(i), x)
          ),
        ),
      oneof_list(["a", "id", "name", "population", "a b", "let"]),
      list_size(int_range(1, max_fields), atom),
    )
  );
};
let probe_render = e =>
  utility.exp_to_seg(~inline=true, e) |> utility.seg_to_string;

/* What is shown is no wider than allowed, and as wide as it says. */
let fits_and_says_its_width = (~available, ~reported, printed) =>
  reported <= available && reported == display_width(printed);

let check_widths = (~limit, term) => {
  for (available in 1 to limit) {
    let (abbr, reported) = ProbeUtil.abbreviate(utility, available, term);
    let printed = probe_render(abbr);
    if (!fits_and_says_its_width(~available, ~reported, printed)) {
      failf(
        "printed width law for %s: budget %d, printed %s in %d columns, reported %d",
        probe_render(term),
        available,
        printed,
        display_width(printed),
        reported,
      );
    };
  };
};

/* At its own width a probe keeps its full display, including runtime names. */
let check_form_width = (~through=0, term) => {
  let full = probe_render(Abbreviate.full_value(term));
  let limit = display_width(full);
  check_widths(~limit=max(limit, through), term);
  check(
    string,
    "whole at its printed width: " ++ full,
    full,
    displayed(limit, term),
  );
};

/* Fill the grammar samples' expression holes. Give empty containers an
   element, and use a real label and a rule for the projection and case. */
let form_sample = (cls: Exp.cls, inner: Exp.t) => {
  module G = IdTagged.FreshGrammar;
  let sample =
    Test_Grammar.sample_expression(cls)
    |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());
  switch (cls) {
  | ListLit => values([inner])
  | Module =>
    G.Exp.module_([
      G.Mod.mod_let(G.Pat.var("x"), inner),
      G.Mod.mod_exp(inner),
    ])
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

let form_test = (name, make) =>
  test_case(
    "printed width law: " ++ name,
    `Slow,
    () => {
      let term = make(E.var("x"));
      check_form_width(term);
      check_form_width(make(term));
      check_form_width(E.bin_op(Int(Plus), term, E.int(1)));
      check_form_width(E.bin_op(Int(Plus), E.int(1), term));
    },
  );

let form_tests =
  List.map(Exp.all_of_cls, ~f=cls =>
    form_test(Exp.show_cls(cls), form_sample(cls))
  )
  @ [
    form_test("pipeline", e => E.ap(Reverse, E.var("f"), e)),
    form_test("type-applied function", e =>
      E.ap(
        Forward,
        E.typ_ap(E.var("f"), IdTagged.FreshGrammar.Typ.int()),
        e,
      )
    ),
  ];

let identity = name =>
  E.fn(IdTagged.FreshGrammar.Pat.var("x"), E.var("x"), None, name);

let value_hard_cap_tests = {
  let fn = identity(None);
  let closed = E.closure(Environment.empty, fn);
  List.map(
    [
      ("functions in a list", values([fn, closed, identity(None)])),
      ("function field", E.tuple_entries([E.labeled("f", closed)])),
      ("application under a closure", E.ap(Forward, closed, E.int(1))),
      (
        "application of a builtin",
        E.ap(Forward, E.builtin_fun(Print), E.int(1)),
      ),
      ...List.map(
           [
             "?.foo.bar",
             "x.a.b",
             "longname.b",
             "x.`a b`",
             "[]:: case 77 end",
             "f()",
             "f(1)",
             "f((1, 2))",
             "string_sub(_, 1, 2)",
             "f(_, 1)",
             "of_alfa_exp fun x -> x end",
           ],
           ~f=s =>
           (s, parse(s))
         ),
    ],
    ~f=((name, value)) =>
    test_case("printed width law: " ++ name, `Quick, () =>
      check_form_width(~through=40, value)
    )
  );
};

/* Nest runtime placeholders inside data and incomplete calls left in probes. */
let gen_value = {
  open QCheck.Gen;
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
      map(
        E.builtin_fun,
        oneof_list([
          Language.BuiltinFun.Convert(StringOfFloat),
          Convert(IntOfString),
        ]),
      ),
      display_atom,
      map(E.string, oneof_list(["", "abc", "a界bc"])),
      return(E.dynamic_error_hole(E.int(1), DivideByZero)),
      return(E.constructor("None", None)),
      return(E.tuple([])),
      return(E.empty_hole()),
      map(E.label_lit, oneof_list(["a b", "let", "界"])),
      return(parse("f()")),
    ]);
  let rec value = depth =>
    if (depth == 0) {
      leaf;
    } else {
      let inner = value(depth - 1);
      oneof([
        leaf,
        map(E.closure(Environment.empty), inner),
        map(values, list_size(int_range(0, 5), inner)),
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
        record_of(~max_fields=3, inner),
        map(
          args =>
            E.deferred_ap(
              E.builtin_fun(String(Sub)),
              [E.deferral(InAp), ...args],
            ),
          list_size(int_range(0, 2), inner),
        ),
        map2(
          (names, e) =>
            E.typ_fun(
              switch (List.map(names, ~f=IdTagged.FreshGrammar.TPat.var)) {
              | [name] => name
              | names => TPat.fresh(Tuple(names))
              },
              e,
              None,
            ),
          oneof_list([["a"], ["a", "b"], ["first", "b", "c"]]),
          inner,
        ),
      ]);
    };
  value(3);
};

let display_record = record_of(display_atom);
/* A list with items of one form: options, constructors, lists, pairs, records or
   plain data. */
let some = x => E.ap(Forward, E.constructor("Some", None), x);
let gen_items = atom => {
  open QCheck.Gen;
  let option =
    oneof([map(some, atom), return(E.constructor("None", None))]);
  let constructor =
    map(s => E.constructor(s, None), oneof_list(["Red", "Green", "Blue"]));
  let list = map(values, list_size(int_range(0, 4), atom));
  let pair = map2((x, y) => E.tuple([x, y]), atom, atom);
  oneof_list([option, constructor, list, pair, record_of(atom), atom])
  >>= (item => list_size(int_range(2, 12), item));
};
let count_mark = n => E.var(ellipsis ++ "+" ++ string_of_int(n));
/* These are displayable data, so the same trees can be turned into
   patterns for the readback law. Runtime placeholders have no such syntax. */
let display_values = atom => {
  let record = record_of(atom);
  open QCheck.Gen;
  let constructor =
    map(
      s => E.constructor(s, None),
      oneof_list(["A", "Some", "Temperature"]),
    );
  let item =
    oneof([
      record,
      atom,
      constructor,
      map2(E.ap(Forward), constructor, atom),
      map(x => E.parens(x), atom),
      return(E.tuple([])),
    ]);
  let pair = map2((x, y) => E.tuple([x, y]), item, item);
  let list = map(values, list_size(int_range(0, 12), item));
  oneof([
    item,
    pair,
    list,
    map(values, gen_items(atom)),
    record,
    map2((x, y) => E.tuple([E.tuple([x, y]), y]), item, record),
    map2(
      (x, y) => E.tuple_entries([E.labeled("a", x), Unlabeled(y)]),
      item,
      item,
    ),
    map2(E.cons(~ty=Typ.unsettled), item, list),
  ]);
};

let samples = atom => {
  let data = QCheck.make(display_values(atom));
  /* A probe shows values. Patterns and types are only parts of them. */
  QCheck.oneof_weighted([
    (4, QCheck.map((v): Any.t => Exp(v), data)),
    (1, QCheck.map((v): Any.t => Pat(ProofHacks.exp_to_pat(v)), data)),
    (
      1,
      QCheck.map(
        (t): Any.t => Typ(t),
        QCheck_Util.arb_typ(~minimal_idents=true, 10),
      ),
    ),
  ]);
};
let runtime_values = {
  open QCheck.Gen;
  let name = map(n => String.make(n, 'f'), int_range(12, 32));
  let error = E.dynamic_error_hole(E.int(1), DivideByZero);
  let fn =
    map(
      s =>
        E.fn(IdTagged.FreshGrammar.Pat.var("x"), E.int(1), None, Some(s)),
      name,
    );
  let builtin =
    Language.BuiltinFun.(
      List.filter(all, ~f=f => String.length(to_string(f)) >= 12)
      |> List.map(~f=f => E.builtin_fun(f))
      |> oneof_list
    );
  let raw = oneof([return(error), fn, builtin, display_atom]);
  let wrap =
    oneof_list([
      x => E.closure(Environment.empty, x),
      x =>
        E.projector(
          {
            kind: ProjectorKind.Fold,
            model: "",
          },
          x,
        ),
      x => E.asc(x, Typ.unsettled),
      x => E.filter(Residue(0, (Step, One)), x),
      x =>
        E.filter(
          Filter({
            act: (Eval, All),
            pat: E.int(0),
          }),
          x,
        ),
    ]);
  map2((wrap, x) => (wrap(x), x), wrap, raw);
};

/* Pair a runtime value with the same value before invisible wrappers. */
let hidden_values = {
  module G = IdTagged.FreshGrammar;
  open QCheck.Gen;
  let implicit = (tag: IdTagged.IdTag.t) => {
    ...tag,
    ids: [Util.Id.mk_implicit()],
  };
  let tp = G.TPat.var("a");
  let abstract = (body, name) =>
    E.typ_fun(
      {
        ...tp,
        annotation: implicit(tp.annotation),
      },
      body,
      name,
    );
  let constructor = name => {
    let c = E.constructor(name, None);
    (
      E.typ_ap(
        {
          ...c,
          annotation: implicit(c.annotation),
        },
        Typ.unsettled,
      ),
      c,
    );
  };
  let items = (ascribe, n) => {
    let (inserted, plain) = constructor("Some");
    let item = (c, i) => E.ap(Forward, c, E.int(i));
    let first = item(plain, n);
    let list = x => values([x, item(plain, n + 1)]);
    let wrapped = ascribe ? E.asc(first, Typ.unsettled) : item(inserted, n);
    (list(wrapped), list(first));
  };
  let records =
    map2(
      (first, others) =>
        (
          values([E.closure(Environment.empty, first), ...others]),
          values([first, ...others]),
        ),
      display_record,
      list_size(int_range(1, 4), display_record),
    );
  oneof([
    runtime_values,
    records,
    map2(items, bool, int_range(0, 8)),
    map(constructor, oneof_list(["Some", "LongConstructor"])),
    map(x => (abstract(x, None), x), oneof([gen_value, source_atom])),
    map(
      name => (abstract(identity(None), name), identity(name)),
      oneof_list([Some("id"), Some("long_function_name")]),
    ),
  ]);
};

let show = any => seg_to_str(fst(measure(any)));
let shorten = (available, any: Any.t): (Any.t, int) =>
  switch (any) {
  | Exp(e) =>
    let (x, w) = ProbeUtil.abbreviate(utility, available, e);
    (Exp(x), w);
  | Pat(p) =>
    let (x, w) = abbreviate_pat(~available, p);
    (Pat(x), w);
  | Typ(t) =>
    let (x, w) = abbreviate_typ(~available, t);
    (Typ(x), w);
  | Mod(_)
  | Hyp(_)
  | MPat(_)
  | Rul(_)
  | Drv(_)
  | Any(_)
  | TPat(_)
  | Sig(_)
  | Label(_) => assert(false)
  };

/* Reading back. A shortened number is held in a Var for display. An exact
   scientific spelling has no mark and reads as a float in either sort. */
let marked = s => String.is_substring(s, ~substring=ellipsis);

/* The shown term with a hole for each cut token. */
let with_holes = (kept: Any.t): Any.t =>
  Any.map_term(
    ~f_exp=
      (k, e) =>
        switch (e.term) {
        | Var(s)
        | Atom(String(s)) when marked(s) => Exp.fresh(EmptyHole)
        | Var(s) when Token.is_float(s) =>
          Exp.fresh(Atom(Float(float_of_string(s))))
        /* A minus and a number read as the negation. */
        | Atom(Int(n)) when Atom.is_negative(Int(n)) =>
          E.un_op(Int(Minus), E.big_int(Util.Bigint.neg(n)))
        /* Unmarked syntax keeps its constructor. Look inside for cuts. */
        | _ => k(e)
        },
    ~f_pat=
      (k, p) =>
        switch (p.term) {
        | Var(s)
        | Atom(String(s)) when marked(s) => Pat.fresh(EmptyHole)
        | Var(s) when Token.is_float(s) =>
          Pat.fresh(Atom(Float(float_of_string(s))))
        /* Unmarked syntax keeps its constructor. Look inside for cuts. */
        | _ => k(p)
        },
    ~f_label=
      (k, l) =>
        switch (l.term) {
        | Label(s) when marked(s) => IdTagged.FreshGrammar.Label.empty_hole()
        /* Unmarked syntax keeps its constructor. Look inside for cuts. */
        | _ => k(l)
        },
    ~f_typ=
      (k, t) =>
        switch (t.term) {
        | Var(v) when marked(TyVar.written(v)) =>
          Typ.fresh(Unknown(Internal))
        /* Unmarked syntax keeps its constructor. Look inside for cuts. */
        | _ => k(t)
        },
    ~f_sig=
      (k, s) =>
        switch (s.term) {
        | Invalid(text) when marked(text) => Sig.fresh(EmptyHole)
        /* Unmarked syntax keeps its constructor. Look inside for cuts. */
        | _ => k(s)
        },
    ~f_tpat=
      (k, t) =>
        switch (t.term) {
        | Var(v) when marked(TyVar.written(v)) => TPat.fresh(EmptyHole)
        /* Unmarked syntax keeps its constructor. Look inside for cuts. */
        | _ => k(t)
        },
    kept,
  );

/* The shown text with `?` for each cut token. */
let text_with_holes = (kept: Any.t): string => {
  let segment = fst(measure(kept));
  token_sorts(segment)
  |> List.filter_map(~f=((s, _)) => marked(s) ? Some(s) : None)
  |> List.sort(~compare=(a, b) =>
       Int.compare(String.length(b), String.length(a))
     )
  |> List.fold(~init=seg_to_str(segment), ~f=(text, pattern) =>
       String.substr_replace_all(text, ~pattern, ~with_="?")
     );
};

/* The text read as source of the same sort as [kept]. */
let read_as = (kept: Any.t, text: string): Any.t =>
  switch (kept) {
  | Exp(_) => Exp(AtOnce.exp(text))
  | Pat(_) =>
    switch (AtOnce.exp("let " ++ text ++ " = 0 in 0").term) {
    | Let(p, _, _) => Pat(p)
    /* The wrapper must survive parsing for us to extract its child. */
    | _ => fail(text)
    }
  | Typ(_) =>
    switch (AtOnce.exp("type T = " ++ text ++ " in 0").term) {
    | TyAlias(_, t, _) => Typ(t)
    /* The wrapper must survive parsing for us to extract its child. */
    | _ => fail(text)
    }
  | Mod(_)
  | Hyp(_)
  | MPat(_)
  | Rul(_)
  | Drv(_)
  | Any(_)
  | TPat(_)
  | Sig(_)
  | Label(_) => assert(false)
  };

/* With a hole for each mark, the shown text reads as the shown term. */
let reads_back = (kept: Any.t): bool =>
  Printed.equal.any(
    with_holes(kept),
    read_as(kept, text_with_holes(kept)),
  );

let item_tests = [
  test_case(
    "every item left out of a signature or module has the same mark",
    `Quick,
    () => {
      let mark = (name, src) => {
        let term = parse(src);
        for (budget in 1 to display_width(render_exp(term))) {
          let shown = abbreviate_term_and_render(~available=budget, term);
          check(bool, name ++ ": " ++ shown, false, String.mem(shown, '?'));
        };
      };
      mark("module", "{let x = 1; let y = 2; let z = 3}");
      let shown =
        abbreviate_and_render(
          ~available=20,
          "f@<{let x : Int; let y : String}>(1)",
        );
      check(string, "signature", "f @< { … } > (1)", shown);
    },
  ),
];

let annotation_tests = [
  test_case(
    "a short type trial does not name the entire signature",
    `Quick,
    () => {
      let load = (size, closed) => {
        let members =
          List.init(size, ~f=i =>
            Sig.val_item("v" ++ string_of_int(i), Typ.fresh(Atom(Int)))
          );
        let s: TermBase.signature =
          closed ? Closed(ClosedSig.of_items(members)) : Open(members);
        let t = Typ.fresh(Sig(s));
        let before = IdTagged.built^;
        let (_, width) = abbreviate_typ(~available=12, t);
        let cost = IdTagged.built^ - before;
        check(bool, "fits", true, width <= 12);
        cost;
      };
      List.iter([false, true], ~f=closed =>
        check(
          int,
          "no rebuilding past the trial budget",
          load(64, closed),
          load(1024, closed),
        )
      );
    },
  ),
  test_case(
    "the type guard counts places without copying a shared arrow",
    `Quick,
    () => {
      let arrows = depth =>
        Test_TypWalk.functions(depth, Typ.fresh(Atom(Int)));
      let small = arrows(4);
      let before = IdTagged.built^;
      let render = t => {
        check(
          int,
          "no type rebuilt for the trial",
          0,
          IdTagged.built^ - before,
        );
        measure(Typ(t));
      };
      let (kept, _) =
        Abbreviate.abbreviate_typ(~render, ~available=256, small);
      check(bool, "original type", true, phys_equal(kept, small));
      let big = arrows(20);
      let render = t => {
        if (phys_equal(t, big)) {
          fail("the shared type reached the printer whole");
        };
        measure(Typ(t));
      };
      let (_, width) = Abbreviate.abbreviate_typ(~render, ~available=8, big);
      check(bool, "limited", true, width <= 8);
    },
  ),
  test_case(
    "a signature in a value keeps its types, cut or whole",
    `Quick,
    () => {
      let value = AtOnce.exp("f@<{let x : Int; let y : String}>(1)");
      let shown = budget =>
        utility.seg_to_string(
          fst(ProbeUtil.abbreviated_seg_of(utility, budget, value)),
        );
      let whole = shown(100);
      check(string, "whole", "f @< { let x:Int; let y:String } > (1)", whole);
      /* A name without its type would look like all that the item says. */
      for (budget in 1 to display_width(whole)) {
        let shown = shown(budget);
        List.iter(["let x;", "let x }", "let y;", "let y }"], ~f=substring =>
          check(bool, shown, false, String.is_substring(shown, ~substring))
        );
      };
    },
  ),
];

/* A closure is not printed, so it must not cost its value a column. */
let closure_tests = [
  test_case("a closure takes no room", `Quick, () =>
    List.iter(
      ["fun x -> x", "typfun a -> [1, 2]", "case y | 1 => 2 end"],
      ~f=src => {
        let value = Test_Evaluator_Prelude.parse_exp(src);
        let closed =
          IdTagged.FreshGrammar.Exp.closure(Environment.empty, value);
        let shown = (width, e) =>
          render_exp(fst(abbreviate_exp(~available=width, e)));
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
  @ field_search_tests
  @ prefix_tests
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
  @ module_abbreviation_tests
  @ [
    test_case(
      "An exact exponent reads as a number in expressions and patterns",
      `Quick,
      () =>
      List.iter(
        [
          (Exp(E.float(10.0)): Any.t),
          Pat(IdTagged.FreshGrammar.Pat.float(10.0)),
        ],
        ~f=x => {
          let (short, _) = shorten(3, x);
          check(string, "exact exponent", "1e1", show(short));
          check(bool, "read back", true, reads_back(short));
        },
      )
    ),
  ]
  @ item_tests
  @ annotation_tests,
);
