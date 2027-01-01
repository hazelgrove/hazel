open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let testable_exp =
  testable(
    Fmt.using(Exp.show, Fmt.string),
    Equality.(
      equality({
        ...syntactic_settings,
        ignore_parens: true,
        ignore_projectors: true,
        ignore_function_names: true,
      }).
        exp
    ),
  );

/* Stand-in base expression: transforms are applied to this */
let table = IdTagged.FreshGrammar.Exp.var("table");

let assert_transforms = (transforms, expected_str) => {
  let result = TableTransforms.apply_transforms(table, transforms);
  let expected =
    switch (Parser.to_term(expected_str, ~root=Sort.Exp)) {
    | Some(exp) => exp
    | None => fail("Failed to parse expected: " ++ expected_str)
    };
  check(testable_exp, expected_str, expected, result);
};

let mk_table = (rows: list(list((string, Exp.t)))): Exp.t =>
  IdTagged.FreshGrammar.Exp.(
    list_lit(
      ~ty=Language.Typ.unsettled,
      List.map(rows, ~f=fields =>
        parens(
          tuple_entries(List.map(~f=((l, v)) => labeled(l, v), fields)),
        )
      ),
    )
  );

/* --- parse_table tests --- */

let parse_table_tests = {
  module G = IdTagged.FreshGrammar.Exp;
  [
    test_case(
      "parse_table: simple 2-column table",
      `Quick,
      () => {
        let tbl =
          mk_table([
            [("x", G.int(1)), ("y", G.int(2))],
            [("x", G.int(3)), ("y", G.int(4))],
          ]);
        switch (TableCore.parse_table(tbl)) {
        | Some((headers, rows)) =>
          check(
            list(option(string)),
            "headers",
            [Some("x"), Some("y")],
            headers,
          );
          check(int, "row count", 2, List.length(rows));
          check(
            int,
            "col count row 0",
            2,
            List.length(List.nth_exn(rows, 0)),
          );
          check(
            int,
            "col count row 1",
            2,
            List.length(List.nth_exn(rows, 1)),
          );
        | None => fail("Expected Some table data")
        };
      },
    ),
    test_case(
      "parse_table: empty list returns None",
      `Quick,
      () => {
        let tbl = G.list_lit(~ty=Language.Typ.unsettled, []);
        check(
          bool,
          "empty list",
          true,
          Option.is_none(TableCore.parse_table(tbl)),
        );
      },
    ),
    test_case(
      "parse_table: rows cast to a signature, or to a tuple type with one",
      `Quick,
      () =>
      List.iter(
        ~f=
          ((program, headers)) =>
            check(
              option(list(option(string))),
              program,
              headers,
              Parser.to_term(program, ~root=Sort.Exp)
              |> Option.value_or_thunk(~default=() =>
                   fail("Failed to parse table: " ++ program)
                 )
              |> TableCore.parse_table
              |> Option.map(~f=fst),
            ),
        [
          (
            "[(((a=[1], b=2) : (a=[Int], b=Int)) : (a=[?], b=Int))]",
            Some([Some("a"), Some("b")]),
          ),
          ("[{ let a = 1 } : { let a : Int }]", None),
          ("[({ let a = 1 } : { let a : Int }) : ?]", None),
          (
            "[(a={ let x = 1 } : { let x : Int }, b=2) : (a=?, b=Int)]",
            Some([Some("a"), Some("b")]),
          ),
          (
            "[(a={ let x = 1 }, b=2) : (a={ let x : Int }, b=Int)]",
            Some([Some("a"), Some("b")]),
          ),
        ],
      )
    ),
    test_case(
      "parse_table: outer row ascription does not rewrite scoped type names in cells",
      `Quick,
      () => {
        let has_invalid_typ = (e: Exp.t): bool => {
          let found = ref(false);
          let _: Exp.t =
            Exp.map_term(
              ~f_typ=
                (continue, ty) => {
                  switch (ty.term) {
                  | Unknown(Hole(Invalid(_))) => found := true
                  /* Only this invalid hole marks failed resolution.
                     The walk still visits every type's children. */
                  | _ => ()
                  };
                  continue(ty);
                },
              e,
            );
          found^;
        };
        List.iter(
          [
            "[(a=(? : {let x : T}), b=0) : ?]",
            "[(a={ let x = 1 } : { let x : T }, b=2) : (a=?, b=Int)]",
          ],
          ~f=program => {
            let parsed =
              Parser.to_term(program, ~root=Sort.Exp)
              |> Option.value_or_thunk(~default=() =>
                   fail("Failed to parse table: " ++ program)
                 );
            switch (TableCore.parse_table(parsed)) {
            | Some((headers, [[cell_a, _]])) =>
              check(
                list(option(string)),
                program ++ " headers",
                [Some("a"), Some("b")],
                headers,
              );
              check(
                bool,
                program ++ " cell a has no Invalid type node",
                false,
                has_invalid_typ(cell_a),
              );
            /* Only a single pair of cells matches the written row. */
            | _ => fail("expected 1x2 table for: " ++ program)
            };
          },
        );
        /* When lexical ctx is threaded, outer row ascriptions with open
           signatures also resolve scoped type names rather than Invalid. */
        let ctx =
          Ctx.extend_alias(
            Ctx.empty,
            TyVar.of_written("T"),
            Id.invalid,
            Typ.temp(Atom(Int)),
          );
        let outer_scoped =
          Parser.to_term(
            "[(a={ let x = 1 }, b=2) : (a={ let x : T }, b=Int)]",
            ~root=Sort.Exp,
          )
          |> Option.value_exn;
        switch (TableCore.parse_table(~ctx, outer_scoped)) {
        | Some((_, [[cell_a, _]])) =>
          check(
            bool,
            "outer row asc resolves T with ctx",
            false,
            has_invalid_typ(cell_a),
          )
        /* Only the exact one-row, two-column fixture identifies cell a. */
        | _ => fail("expected 1x2 table for outer_scoped")
        };
      },
    ),
    test_case(
      "parse_table: non-list returns None",
      `Quick,
      () => {
        let not_a_table = G.int(42);
        check(
          bool,
          "int",
          true,
          Option.is_none(TableCore.parse_table(not_a_table)),
        );
      },
    ),
    test_case(
      "parse_table: mismatched headers returns None",
      `Quick,
      () => {
        let tbl =
          mk_table([
            [("x", G.int(1)), ("y", G.int(2))],
            [("a", G.int(3)), ("b", G.int(4))],
          ]);
        check(
          bool,
          "mismatched",
          true,
          Option.is_none(TableCore.parse_table(tbl)),
        );
      },
    ),
    test_case(
      "parse_table: single row table",
      `Quick,
      () => {
        let tbl =
          mk_table([[("name", G.string("Alice")), ("age", G.int(30))]]);
        switch (TableCore.parse_table(tbl)) {
        | Some((headers, rows)) =>
          check(
            list(option(string)),
            "headers",
            [Some("name"), Some("age")],
            headers,
          );
          check(int, "row count", 1, List.length(rows));
        | None => fail("Expected Some table data")
        };
      },
    ),
  ];
};

/* --- Transform tests: apply to `table` and compare result expressions --- */

let transform_tests = [
  test_case("drop_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.drop_column("col")],
      {|table |> map(_, omit_labels(_, col))|},
    )
  ),
  test_case("drop_column with capitalized and quoted names", `Quick, () =>
    assert_transforms(
      [
        TableTransforms.drop_column("Grade"),
        TableTransforms.drop_column("two words"),
      ],
      {|table |> map(_, omit_labels(_, Grade)) |> map(_, omit_labels(_, `two words`))|},
    )
  ),
  test_case("rename_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.rename_column("old_col", "new_col")],
      {|table |> map(_, fun r -> (omit_labels(r, old_col)) ... (new_col=r.old_col))|},
    )
  ),
  test_case("add_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.add_column()],
      {|table |> map(_, fun r -> r ... (?=?))|},
    )
  ),
  test_case("convert_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.convert_column("price", "string_of_int")],
      {|table |> map(_, fun r -> r ... (price=string_of_int(r.price)))|},
    )
  ),
  test_case("clear_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.clear_column("col")],
      {|table |> map(_, fun r -> r ... (col=?))|},
    )
  ),
  test_case("noop_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.noop_column("col")],
      {|table |> map(_, fun r -> r ... (col=r.col))|},
    )
  ),
  test_case("group_by_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.group_by_column("category")],
      {|table |> group_on_key(_, fun row -> row.category)|},
    )
  ),
  test_case("filter_by_column (equals)", `Quick, () =>
    assert_transforms(
      [TableTransforms.filter_by_column(Poly(Equals), "score")],
      {|table |> filter(_, fun row -> row.score == ?)|},
    )
  ),
  test_case("custom_filter (open predicate)", `Quick, () =>
    assert_transforms(
      [TableTransforms.custom_filter()],
      {|table |> filter(_, fun row -> ?)|},
    )
  ),
  test_case("string_match_filter", `Quick, () =>
    assert_transforms(
      [TableTransforms.string_match_filter("name")],
      {|table |> filter(_, fun row -> string_match(?, row.name))|},
    )
  ),
  test_case("drop_nones_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.drop_nones_column("optional_col")],
      {|table |> filter_map(_, fun row -> option_map(row.optional_col, fun v -> row ... (optional_col=v)))|},
    )
  ),
  test_case("provide_default_column", `Quick, () =>
    assert_transforms(
      [TableTransforms.provide_default_column("opt")],
      {|table |> map(_, fun row -> row ... (opt=case row.opt | None => ?| Some(v) => v end))|},
    )
  ),
];

/* --- sort_column tests --- */

let sort_tests = [
  test_case(
    "sort_column: Int ascending",
    `Quick,
    () => {
      let int_ty = Typ.fresh(Atom(Int));
      switch (TableTransforms.sort_column(Some(int_ty), "age", false)) {
      | Some(transforms) =>
        assert_transforms(
          transforms,
          {|table |> sort(fun (r1, r2) -> int_compare(r1.age, r2.age), _)|},
        )
      | None => fail("Expected Some transforms for Int sort")
      };
    },
  ),
  test_case(
    "sort_column: Int descending wraps comparator in invert_ord",
    `Quick,
    () => {
      let int_ty = Typ.fresh(Atom(Int));
      switch (TableTransforms.sort_column(Some(int_ty), "age", true)) {
      | Some(transforms) =>
        assert_transforms(
          transforms,
          {|table |> sort(fun (r1, r2) -> invert_ord(int_compare(r1.age, r2.age)), _)|},
        )
      | None => fail("Expected Some transforms for descending sort")
      };
    },
  ),
  test_case(
    "sort_column: Float ascending",
    `Quick,
    () => {
      let float_ty = Typ.fresh(Atom(Float));
      switch (TableTransforms.sort_column(Some(float_ty), "price", false)) {
      | Some(transforms) =>
        assert_transforms(
          transforms,
          {|table |> sort(fun (r1, r2) -> float_compare(r1.price, r2.price), _)|},
        )
      | None => fail("Expected Some transforms for Float sort")
      };
    },
  ),
  test_case(
    "sort_column: Bool returns None",
    `Quick,
    () => {
      let bool_ty = Typ.fresh(Atom(Bool));
      check(
        bool,
        "no sort for Bool",
        true,
        Option.is_none(
          TableTransforms.sort_column(Some(bool_ty), "flag", false),
        ),
      );
    },
  ),
  test_case("sort_column: None type returns None", `Quick, () =>
    check(
      bool,
      "no sort without type",
      true,
      Option.is_none(TableTransforms.sort_column(None, "col", false)),
    )
  ),
];

/* --- Type utility tests --- */

let mk_list_ty = (cols: list((string, Typ.t))) =>
  IdTagged.FreshGrammar.Typ.(
    list(prod_entries(List.map(~f=((l, t)) => labeled(l, t), cols)))
  );

let type_utility_tests = {
  module T = IdTagged.FreshGrammar.Typ;
  [
    test_case(
      "get_column_type_from_ty: finds column type",
      `Quick,
      () => {
        let ty = mk_list_ty([("x", T.int()), ("y", T.float())]);
        switch (TableTransforms.get_column_type_from_ty(ty, "y")) {
        | Some(col_ty) =>
          check(
            bool,
            "is Float",
            true,
            switch (col_ty.term) {
            | Atom(Float) => true
            | _ => false
            },
          )
        | None => fail("Expected Some column type")
        };
      },
    ),
    test_case(
      "get_column_type_from_ty: missing column returns None",
      `Quick,
      () => {
        let ty = mk_list_ty([("x", T.int())]);
        check(
          bool,
          "missing col",
          true,
          Option.is_none(TableTransforms.get_column_type_from_ty(ty, "z")),
        );
      },
    ),
    test_case(
      "get_column_type_from_ty: non-list type returns None",
      `Quick,
      () => {
        let ty = Typ.fresh(Atom(Int));
        check(
          bool,
          "non-list",
          true,
          Option.is_none(TableTransforms.get_column_type_from_ty(ty, "x")),
        );
      },
    ),
    test_case(
      "get_columns: extracts column names",
      `Quick,
      () => {
        let ty =
          mk_list_ty([("a", T.int()), ("b", T.string()), ("c", T.bool())]);
        switch (TableTransforms.get_columns(ty)) {
        | Some(cols) =>
          check(list(string), "column names", ["a", "b", "c"], cols)
        | None => fail("Expected Some columns")
        };
      },
    ),
    test_case(
      "get_columns: non-list returns None",
      `Quick,
      () => {
        let ty = Typ.fresh(Atom(Int));
        check(
          bool,
          "non-list",
          true,
          Option.is_none(TableTransforms.get_columns(ty)),
        );
      },
    ),
    test_case(
      "can_move_column: boundary checks",
      `Quick,
      () => {
        let cols = Some(["a", "b", "c"]);
        check(
          bool,
          "a cannot move left",
          false,
          TableTransforms.can_move_column(cols, "a", true),
        );
        check(
          bool,
          "a can move right",
          true,
          TableTransforms.can_move_column(cols, "a", false),
        );
        check(
          bool,
          "c can move left",
          true,
          TableTransforms.can_move_column(cols, "c", true),
        );
        check(
          bool,
          "c cannot move right",
          false,
          TableTransforms.can_move_column(cols, "c", false),
        );
        check(
          bool,
          "b can move left",
          true,
          TableTransforms.can_move_column(cols, "b", true),
        );
        check(
          bool,
          "b can move right",
          true,
          TableTransforms.can_move_column(cols, "b", false),
        );
        check(
          bool,
          "unknown col cannot move",
          false,
          TableTransforms.can_move_column(cols, "z", true),
        );
        check(
          bool,
          "None columns cannot move",
          false,
          TableTransforms.can_move_column(None, "a", true),
        );
      },
    ),
    test_case(
      "move_column: swaps adjacent columns",
      `Quick,
      () => {
        let ty =
          mk_list_ty([
            ("a", T.int()),
            ("b", T.float()),
            ("c", T.string()),
          ]);
        switch (TableTransforms.move_column(Some(ty), "b", true)) {
        | Some(t) => assert_transforms([t], {|table.(b, a, c)|})
        | None => fail("Expected Some transform for move")
        };
      },
    ),
    test_case(
      "move_column: out of bounds returns None",
      `Quick,
      () => {
        let ty = mk_list_ty([("a", T.int()), ("b", T.float())]);
        check(
          bool,
          "a cannot move left",
          true,
          Option.is_none(TableTransforms.move_column(Some(ty), "a", true)),
        );
        check(
          bool,
          "b cannot move right",
          true,
          Option.is_none(TableTransforms.move_column(Some(ty), "b", false)),
        );
      },
    ),
  ];
};

/* --- TableProj.error tests --- */

let mk_info = (elaborated: option(Exp.t)): ProjectorBase.info => {
  id: Id.invalid,
  syntax: [],
  statics: None,
  dynamics: None,
  elaborated,
  utility: ProjectorInfo.utility_shown,
};

/* A table lifted into a one-field labeled tuple is still a table. */
let lifted_table_type_test =
  test_case(
    "get_type_from_info: a lifted table has its own type",
    `Quick,
    () => {
      let program =
        switch (
          Parser.to_term(
            "let t : (rows=[(x=Int, y=Int)]) = [(x=1, y=2)] in t",
            ~root=Sort.Exp,
          )
        ) {
        | Some(exp) => exp
        | None => fail("Failed to parse the program")
        };
      let (map, _) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), program);
      let table_id =
        switch (program.term) {
        | Let(_, def, _) => Exp.rep_id(def)
        /* a let parses to a let: any other term is a failure */
        | _ => fail("expected a let")
        };
      module T = IdTagged.FreshGrammar.Typ;
      check(
        option(testable(Fmt.using(Typ.show, Fmt.string), Typ.equal)),
        "the table's type",
        Some(mk_list_ty([("x", T.int()), ("y", T.int())])),
        TableTransforms.get_type_from_info({
          ...mk_info(None),
          statics: Id.Map.find(map, table_id),
        }),
      );
    },
  );

let table_proj_error_tests = {
  module G = IdTagged.FreshGrammar.Exp;
  let good_table = mk_table([[("x", G.int(1))], [("x", G.int(2))]]);
  let model =
    switch (TableProj.M.init(Exp(good_table))) {
    | Some(m) => m
    | None => fail("TableProj.init should succeed on a valid table")
    };
  [
    test_case(
      "TableProj.error: None when elaborated is a valid table", `Quick, () =>
      check(
        bool,
        "no error",
        true,
        Option.is_none(
          TableProj.M.error(model, mk_info(Some(good_table))),
        ),
      )
    ),
    test_case(
      "TableProj.error: Some when elaborated is a non-table", `Quick, () =>
      switch (TableProj.M.error(model, mk_info(Some(G.int(42))))) {
      | Some(err) =>
        check(
          bool,
          "error has non-empty message",
          true,
          String.length(err.message) > 0,
        )
      | None => fail("Expected error for non-table elaborated form")
      }
    ),
    test_case(
      "TableProj.error: Some when elaborated is a list of unlabeled tuples",
      `Quick,
      () => {
        /* Without labels the list fails parse_table (headers all None) */
        let unlabeled =
          G.list_lit(
            ~ty=Language.Typ.unsettled,
            [G.parens(G.tuple([G.int(1), G.int(2)]))],
          );
        check(
          bool,
          "has error",
          true,
          Option.is_some(
            TableProj.M.error(model, mk_info(Some(unlabeled))),
          ),
        );
      },
    ),
  ];
};

/* --- TableProj.placeholder tests --- */

/* The columns of code the projector reserves for a one-row table. */
let reserved_width = (cells: list((string, Exp.t))): int => {
  let table = mk_table([cells]);
  let model = TableProj.M.init(Exp(table)) |> Option.value_exn;
  TableProj.M.placeholder(model, mk_info(Some(table))).horizontal;
};

let table_proj_width_tests = {
  module G = IdTagged.FreshGrammar.Exp;
  [
    /* proj-table.css pads each cell by 1.6ch a side, at 0.9 of the code's
       size: 2.9 columns, so a one-character column takes nearly 4 */
    test_case(
      "each column gets room for its padding",
      `Quick,
      () => {
        let width = names =>
          reserved_width(List.map(~f=name => (name, G.int(1)), names));
        let two = width(["a", "b"]);
        let eight = width(["a", "b", "c", "d", "e", "f", "g", "h"]);
        check(bool, "six more columns", true, eight - two >= 6 * 4);
      },
    ),
    test_case(
      "each function cell reserves its printed name",
      `Quick,
      () => {
        let curves = [
          ("a", AtOnce.exp("fun x -> x + 5")),
          ("b", AtOnce.exp("fun x -> x")),
          ("c", AtOnce.exp("fun x -> x * 2")),
        ];
        check(
          int,
          "three <function> cells",
          reserved_width(
            List.map(curves, ~f=((name, _)) =>
              (name, G.var("<function>"))
            ),
          ),
          reserved_width(curves),
        );
      },
    ),
    /* one column's widest cell is its header, the other's its value */
    test_case("each column gets room for its widest cell", `Quick, () =>
      check(
        int,
        "as wide as two wide headers",
        reserved_width([("quantity", G.int(1)), ("customer", G.int(1))]),
        reserved_width([("quantity", G.int(1)), ("b", G.int(12345678))]),
      )
    ),
  ];
};

/* --- packed_renderer round-trip tests --- */

let packed_renderer_tests = {
  module G = IdTagged.FreshGrammar.Exp;
  let renderer = RichProbe.pack_renderer((module TableRenderer), "table");
  let good_table = mk_table([[("x", G.int(1))]]);
  /* Round-trip a packed_model body through the renderer's sexp serializer
     to get back a typed TableRenderer.model. */
  [
    test_case("packed_renderer: id is preserved", `Quick, () =>
      check(string, "id", "table", renderer.id)
    ),
    test_case(
      "packed_renderer: can_handle accepts a labeled table", `Quick, () =>
      check(bool, "accepts", true, renderer.can_handle(Sort.Exp, good_table))
    ),
    test_case("packed_renderer: can_handle rejects a non-table", `Quick, () =>
      check(
        bool,
        "rejects",
        false,
        renderer.can_handle(Sort.Exp, G.int(42)),
      )
    ),
  ];
};

let tests = (
  "TableTransforms",
  parse_table_tests
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=30,
      "Table rows close outer signatures and preserve written cell annotations",
      QCheck.make(
        ~print=QCheck.Print.(pair(bool, int)),
        QCheck.Gen.(pair(bool, int_bound(3))),
      ),
      ((as_int, depth)) => {
        let ty = as_int ? Typ.temp(Atom(Int)) : Typ.temp(Atom(Bool));
        let ctx =
          Ctx.extend_alias(Ctx.empty, TyVar.of_written("T"), Id.invalid, ty);
        let cell = "(? : { let x : T })";
        let row = "(a=" ++ cell ++ ", b=0) : (a={ let x : T }, b=Int)";
        let source =
          "["
          ++ String.make(depth, '(')
          ++ row
          ++ String.make(depth, ')')
          ++ "]";
        let parse = text =>
          Parser.to_term(text, ~root=Sort.Exp) |> Option.value_exn;
        switch (TableCore.parse_table(~ctx, parse(source))) {
        | Some((
            _,
            [[{ term: Asc(inner, { term: Sig(Closed(s)), _ }), _ }, _]],
          )) =>
          Equality.syntactic.exp(
            Exp.strip_wrappers(inner),
            Exp.strip_wrappers(parse(cell)),
          )
          && Option.exists(
               Sig.find_value(Typ.sig_members(~ctx, Closed(s)), "x"),
               ~f=actual =>
               Typ.equal_up_to_aliases(ctx, actual, ty)
             )
        /* Each generated row must expose the first field under its closed cast. */
        | _ => false
        };
      },
    )
  @ transform_tests
  @ sort_tests
  @ type_utility_tests
  @ [lifted_table_type_test]
  @ table_proj_error_tests
  @ table_proj_width_tests
  @ packed_renderer_tests,
);
