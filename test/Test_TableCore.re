/* Tests for TableCore.parse_table.
 *
 * These exercise the full pipeline (parse -> elaborate -> parse_table) rather
 * than testing parse_table on hand-built syntax, because the shapes
 * parse_table needs to recognize (auto-labeled tuples, reordered labels,
 * rows wrapped in Asc by the elaborator's meet-type bridging) are produced
 * by elaboration. Pure-syntax tests for TableProj/transforms live in
 * Test_TableTransforms.re. */

open Alcotest;
open Haz3lcore;

let parse_exp = (s: string) =>
  switch (Parser.to_term(s, ~root=Language.Sort.Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };

let dhexp_of_uexp = u => {
  let (_, elab) =
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Int)),
      u,
    );
  elab;
};

/* Find the first ListLit sub-expression in an elaborated program */
let find_list_lit = (exp: Language.Exp.t): option(Language.Exp.t) => {
  module M = {
    exception Found(Language.Exp.t);
  };
  switch (
    Language.Exp.map_term(
      ~f_exp=
        (cont, e) =>
          switch (e.term) {
          | ListLit(_) => raise(M.Found(e))
          | _ => cont(e)
          },
      exp,
    )
  ) {
  | exception (M.Found(x)) => Some(x)
  | _ => None
  };
};

let elaborate_and_find_list = (program_str: string): Language.Exp.t => {
  let uexp = parse_exp(program_str);
  let elaborated = dhexp_of_uexp(uexp);
  switch (find_list_lit(elaborated)) {
  | Some(e) => e
  | None => Alcotest.fail("No ListLit found in elaborated program")
  };
};

let assert_table_headers =
    (msg: string, expected_headers: list(string), exp: Language.Exp.t) =>
  switch (TableCore.parse_table(exp)) {
  | Some((headers, _rows)) =>
    let header_strs = List.filter_opt(headers);
    Alcotest.(check(list(string), msg, expected_headers, header_strs));
  | None => Alcotest.fail(msg ++ ": parse_table returned None")
  };

let assert_table_shape =
    (
      msg: string,
      expected_headers: list(string),
      expected_row_count: int,
      exp: Language.Exp.t,
    ) => {
  assert_table_headers(msg ++ " headers", expected_headers, exp);
  switch (TableCore.parse_table(exp)) {
  | Some((_headers, rows)) =>
    Alcotest.(
      check(int, msg ++ " row count", expected_row_count, List.length(rows))
    )
  | None => Alcotest.fail(msg ++ ": parse_table returned None")
  };
};

let assert_numeric_columns =
    (msg: string, expected: list(bool), exp: Language.Exp.t) =>
  switch (TableCore.parse_table(exp)) {
  | Some((_headers, rows)) =>
    Alcotest.(
      check(list(bool), msg, expected, TableCore.numeric_columns(rows))
    )
  | None => Alcotest.fail(msg ++ ": parse_table returned None")
  };

/* --- Splice-cell tests --- */

let parse_segment_exn = (s: string): Segment.t =>
  switch (Parser.to_segment(s, ~root=Language.Sort.Exp)) {
  | Some(seg) => seg
  | None => Alcotest.fail("Failed to parse segment: " ++ s)
  };

let splice_of_segment_exn = (seg: Segment.t): Segment.t =>
  switch (TableCore.splice_table_cells(seg)) {
  | Some(spliced) => spliced
  | None => Alcotest.fail("splice_table_cells declined")
  };

/* As text: splices printed as where their borders do not show */
let seg_text = (seg: Segment.t): string =>
  Printer.of_segment(
    ~holes="?",
    ~concave_holes="~",
    Segment.close_splices(seg),
  );

let splice_texts = (seg: Segment.t): list(string) =>
  Segment.direct_splices(seg)
  |> List.map(~f=(s: Haz3lcore.Base.splice) => seg_text(s.content));

/* Wrap the cells of the first list literal nested anywhere in the
 * segment (test surrogate for projecting a table inside a program). */
let rec splice_first_list = (seg: Segment.t): Segment.t =>
  List.map(seg, ~f=(p: Haz3lcore.Base.piece) =>
    switch (p) {
    | Tile(t)
        when List.equal(String.equal, Haz3lcore.Tile.label(t), ["[", "]"]) => (
        switch (TableCore.splice_table_cells([p])) {
        | Some([spliced]) => spliced
        | _ => p
        }: Haz3lcore.Base.piece
      )
    | Tile(t) =>
      Tile({
        ...t,
        children: List.map(t.children, ~f=splice_first_list),
      })
    | p => p
    }
  );

let splice_tests = [
  test_case(
    "scrolled rows share a clamp and tall cells restore full row offsets",
    `Quick,
    () => {
      let syntax =
        "["
        ++ String.concat(~sep=", ", List.init(12, ~f=_ => "(a=1, b=2)"))
        ++ "]"
        |> parse_segment_exn
        |> splice_of_segment_exn;
      let exp =
        switch (MakeTerm.for_projection(syntax)) {
        | Some(Exp(e)) => e
        /* Only a parsed expression can supply the table's cells. */
        | _ => fail("expected a table expression")
        };
      let info: ProjectorBase.info = {
        id: Util.Id.mk(),
        syntax,
        statics: None,
        dynamics: None,
        statics_at: _ => None,
        dynamics_at: _ => None,
        elaborated: Some(dhexp_of_uexp(exp)),
        utility: ProjectorInfo.utility_shown,
      };
      let model = fst(TableProj.M.init(Exp(exp), []) |> Option.value_exn);
      let cells = Segment.direct_splices(syntax);
      check(int, "two cells per row", 24, List.length(cells));
      let first = List.hd_exn(cells);
      let last = List.last_exn(cells);
      let measure = (id): Util.Size.t => {
        width:
          Util.Id.equal(first.id, id)
            ? 12 : Util.Id.equal(last.id, id) ? 20 : 1,
        height: 1,
      };
      check(
        int,
        "widest cells in different rows, plus margins, padding and frame",
        12 + 20 + 2 * (2 + 3) + 4,
        TableProj.M.placeholder(model, info, measure).horizontal,
      );
      let run = (height, expected) => {
        let size = (id): Util.Size.t => {
          width: 1,
          height: Util.Id.equal(first.id, id) ? height : 1,
        };
        let rows = TableProj.M.splice_rows(model, info, size);
        List.iteri(cells, ~f=(i, cell: Haz3lcore.Base.splice) =>
          check(
            int,
            "cell offset",
            expected(i / 2),
            Util.Id.Map.find_exn(rows, cell.id),
          )
        );
      };
      run(1, row => min(9, row + 1));
      run(3, row => row == 0 ? 1 : row + 3);
      let detached =
        TableProj.M.splice_rows(
          model,
          {
            ...info,
            syntax: [],
          },
          _ =>
          fail("measured a detached cell")
        );
      check(
        bool,
        "only this frame owns editors",
        true,
        Util.Id.Map.is_empty(detached),
      );
    },
  ),
  test_case(
    "a row that does not read as cells keeps the others' cells",
    `Quick,
    () => {
      /* 3 is no row of cells, so the fallback keeps it as written. */
      let seg = parse_segment_exn({|[(1, 2), 3]|});
      let spliced = splice_of_segment_exn(seg);
      Alcotest.(
        check(
          list(string),
          "the first row's cells",
          ["1", "2"],
          List.take(splice_texts(spliced), 2),
        )
      );
      Alcotest.(
        check(
          string,
          "the text reads back as written",
          seg_text(seg),
          seg_text(spliced),
        )
      );
    },
  ),
  test_case(
    "splice_table_cells wraps each unlabeled cell value",
    `Quick,
    () => {
      let seg = parse_segment_exn({|[("Alice", 12), ("Bob", 17)]|});
      let spliced = splice_of_segment_exn(seg);
      Alcotest.(
        check(
          list(string),
          "one splice per cell",
          [{|"Alice"|}, "12", {|"Bob"|}, "17"],
          splice_texts(spliced),
        )
      );
      Alcotest.(
        check(
          string,
          "printed text unchanged (splices are transparent)",
          seg_text(seg),
          seg_text(spliced),
        )
      );
    },
  ),
  test_case(
    "splice_table_cells leaves label prefixes outside the splices",
    `Quick,
    () => {
      let seg = parse_segment_exn({|[(name="Alice", age=12)]|});
      let spliced = splice_of_segment_exn(seg);
      Alcotest.(
        check(
          list(string),
          "splices wrap only the values",
          [{|"Alice"|}, "12"],
          splice_texts(spliced),
        )
      );
      /* The spliced syntax still parses as a labeled table, with each
       * cell mapped to its splice. */
      switch (MakeTerm.for_projection(spliced)) {
      | Some(Exp(exp)) =>
        switch (TableCore.parse_table(exp)) {
        | Some((headers, [row])) =>
          Alcotest.(
            check(
              list(option(string)),
              "headers",
              [Some("name"), Some("age")],
              headers,
            )
          );
          Alcotest.(
            check(
              int,
              "each cell carries a splice",
              2,
              row
              |> List.filter_map(~f=TableCore.first_splice_id)
              |> List.length,
            )
          );
        | _ => Alcotest.fail("spliced syntax no longer parses as a table")
        }
      | _ => Alcotest.fail("spliced syntax no longer parses as a term")
      };
    },
  ),
  test_case(
    "splice_table_cells is idempotent",
    `Quick,
    () => {
      let seg = parse_segment_exn({|[(name="Alice", age=12)]|});
      let spliced = splice_of_segment_exn(seg);
      let respliced = splice_of_segment_exn(spliced);
      let ids = (seg: Segment.t) =>
        Segment.direct_splices(seg)
        |> List.map(~f=(s: Haz3lcore.Base.splice) => s.id);
      Alcotest.(
        check(
          bool,
          "re-running adds no splices and keeps ids",
          true,
          List.equal(Id.equal, ids(spliced), ids(respliced)),
        )
      );
    },
  ),
  test_case(
    "elaboration carries cell splices through auto-labeling",
    `Quick,
    () => {
      let seg =
        parse_segment_exn(
          {|type Row = (name=String, age=Int) in
            let t : [Row] = [("Alice", 12), ("Bob", 17)] in t|},
        )
        |> splice_first_list;
      let exp =
        switch (MakeTerm.for_projection(seg)) {
        | Some(Exp(exp)) => exp
        | _ => Alcotest.fail("program did not parse as an expression")
        };
      let elaborated = dhexp_of_uexp(exp);
      let list_exp =
        switch (find_list_lit(elaborated)) {
        | Some(e) => e
        | None => Alcotest.fail("no ListLit in elaborated program")
        };
      assert_table_shape(
        "auto-labeled spliced table",
        ["name", "age"],
        2,
        list_exp,
      );
      switch (TableCore.parse_table(list_exp)) {
      | Some((_, rows)) =>
        Alcotest.(
          check(
            int,
            "every elaborated cell carries a splice id",
            4,
            rows
            |> List.concat
            |> List.filter_map(~f=TableCore.first_splice_id)
            |> List.length,
          )
        )
      | None => Alcotest.fail("parse_table failed on spliced elaboration")
      };
    },
  ),
  test_case(
    "cell splices follow elaboration's label reordering",
    `Quick,
    () => {
      let seg =
        parse_segment_exn(
          {|type Row = (name=String, score=Int) in
            let t : [Row] = [(score=100, name="Alice")] in t|},
        )
        |> splice_first_list;
      /* Splices in source order: 100 first, then "Alice". */
      let by_content =
        Segment.direct_splices(seg)
        |> List.map(~f=(s: Haz3lcore.Base.splice) =>
             (seg_text(s.content), s.id)
           );
      let exp =
        switch (MakeTerm.for_projection(seg)) {
        | Some(Exp(exp)) => exp
        | _ => Alcotest.fail("program did not parse as an expression")
        };
      let elaborated = dhexp_of_uexp(exp);
      let list_exp =
        switch (find_list_lit(elaborated)) {
        | Some(e) => e
        | None => Alcotest.fail("no ListLit in elaborated program")
        };
      switch (TableCore.parse_table(list_exp)) {
      | Some((headers, [row])) =>
        let header_strs = List.filter_map(headers, ~f=Fn.id);
        Alcotest.(
          check(
            list(string),
            "headers reordered to type order",
            ["name", "score"],
            header_strs,
          )
        );
        let cell_ids = List.map(row, ~f=TableCore.first_splice_id);
        Alcotest.(
          check(
            list(option(string)),
            "cells map to the splices of their (reordered) values",
            [Some({|"Alice"|}), Some("100")],
            List.map(cell_ids, ~f=id =>
              Option.bind(id, ~f=id =>
                by_content
                |> List.find(~f=((_, sid)) => Id.equal(sid, id))
                |> Option.map(~f=fst)
              )
            ),
          )
        );
      | _ => Alcotest.fail("parse_table failed on spliced elaboration")
      };
    },
  ),
  test_case(
    "cells survive a trip through text unchanged",
    `Quick,
    () => {
      /* A splice prints `(...)` around content that would run into the
       * code beside it; splicing the reparsed text must drop exactly
       * those parentheses (and keep ones the content itself has, like
       * `(z)`), so that copy/paste, Reparse and slide export don't add a
       * pair per trip. From #2415 (2415/F17). */
      let src = "[(a=x + 1, b=f(y), d=(z), e= -1, g=(1, 5))]";
      let spliced = parse_segment_exn(src) |> splice_of_segment_exn;
      let cells = ["x + 1", "f(y)", "(z)", "-1", "1, 5"];
      Alcotest.(check(list(string), "cells", cells, splice_texts(spliced)));
      let printed = seg_text(spliced);
      let respliced = parse_segment_exn(printed) |> splice_of_segment_exn;
      Alcotest.(
        check(
          list(string),
          "cells after print and reparse",
          cells,
          splice_texts(respliced),
        )
      );
      Alcotest.(
        check(string, "printed again", printed, seg_text(respliced))
      );
    },
  ),
  test_case(
    "padding inside a parenthesized cell value stays outside the cell",
    `Quick,
    () => {
      /* `( 1, 5 )` and `(1, 5)` are the same cell: the whitespace (and
       * any comment) just inside the parentheses goes beside the splice,
       * as it does for an unparenthesized value. From #2415 (2415/F20). */
      let src = "[(a=( 1, 5 ), b=(f(y), z #c# ))]";
      let spliced = parse_segment_exn(src) |> splice_of_segment_exn;
      let cells = ["1, 5", "f(y), z"];
      Alcotest.(check(list(string), "cells", cells, splice_texts(spliced)));
      let printed = seg_text(spliced);
      let respliced = parse_segment_exn(printed) |> splice_of_segment_exn;
      Alcotest.(
        check(
          list(string),
          "cells after print and reparse",
          cells,
          splice_texts(respliced),
        )
      );
    },
  ),
];

let tests = (
  "TableCore.parse_table",
  [
    test_case(
      "Auto-labeled list: labels introduced from type",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            {|type Row = (name=String, age=Int) in
              let t : [Row] = [("Alice", 12), ("Bob", 17)] in t|},
          );
        assert_table_shape("auto-labeled table", ["name", "age"], 2, exp);
      },
    ),
    test_case(
      "Reordered labels: elaboration reorders to match type",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            {|type Row = (name=String, score=Int) in
              let t : [Row] = [(score=100, name="Alice")] in t|},
          );
        assert_table_headers(
          "reordered labels match type order",
          ["name", "score"],
          exp,
        );
      },
    ),
    test_case(
      "Mixed labels: some explicit, some auto",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            {|type Row = (a=Int, b=String, c=Bool) in
              let t : [Row] = [(b="hi", 1, true)] in t|},
          );
        assert_table_headers("mixed labels resolved", ["a", "b", "c"], exp);
      },
    ),
    test_case(
      "Type alias: labels resolve through alias",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            {|type GradebookEntry = (name=String, age=Int, quiz1=Int, quiz2=Int, final=Int) in
              let gradebook : [GradebookEntry] = [
                ("Alice", 12, 8, 9, 87),
                ("Bob", 17, 6, 8, 85)
              ] in gradebook|},
          );
        assert_table_shape(
          "gradebook with type alias",
          ["name", "age", "quiz1", "quiz2", "final"],
          2,
          exp,
        );
      },
    ),
    test_case(
      "Row with empty hole in one column still parses as table",
      `Quick,
      () => {
        /* Elaboration wraps the hole row in Asc(Parens(Tuple), Prod) because
         * its syn type differs from the list's meet type. normalize_row in
         * TableCore must push that ascription through so the row's labeled
         * structure is recognizable. */
        let exp =
          elaborate_and_find_list(
            {|type Row = (name=String, age=Int, score=Int) in
              let t : [Row] = [
                ("Alice", 12, ?),
                ("Bob", 17, 9)
              ] in t|},
          );
        assert_table_shape(
          "row with hole",
          ["name", "age", "score"],
          2,
          exp,
        );
      },
    ),
    test_case(
      "Numeric columns: number literals, not strings or bools",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            {|type Row = (name=String, n=Int, x=Float, ok=Bool) in
              let t : [Row] = [("a", 1, 1.5, true), ("b", 2, 0., false)] in t|},
          );
        assert_numeric_columns(
          "numeric flags",
          [false, true, true, false],
          exp,
        );
      },
    ),
    test_case(
      "Numeric columns: a hole leaves its column unaligned",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            {|type Row = (name=String, age=Int, score=Int) in
              let t : [Row] = [
                ("Alice", 12, ?),
                ("Bob", 17, 9)
              ] in t|},
          );
        assert_numeric_columns("hole in score", [false, true, false], exp);
      },
    ),
    test_case(
      "Numeric columns: negative literals",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            {|type Row = (a=Int, b=Float, c=Int, d=Int) in
              let t : [Row] = [(-5, -1.5, -2, 1), (3, 2., 4, 2)] in t|},
          );
        assert_numeric_columns(
          "negative literals",
          [true, true, true, true],
          exp,
        );
      },
    ),
    test_case(
      "Numeric columns: a number is one in parentheses or with a type, too",
      `Quick,
      () => {
        let columns = (msg, src) =>
          assert_numeric_columns(
            msg,
            [false, true],
            elaborate_and_find_list(src),
          );
        columns(
          "parentheses",
          {|type Row = (name=String, age=Int) in
            let t : [Row] = [("a", (5)), ("b", 2)] in t|},
        );
        columns(
          "a type",
          "let t = [(name=\"a\", age=(-5 : Int)), (name=\"b\", age=2)] in t",
        );
      },
    ),
    test_case(
      "Numeric columns: negation of a non-literal is not numeric",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            {|type Row = (a=Int, b=Bool) in
              let t : [Row] = [(-(1 + 2), !true), (3, false)] in t|},
          );
        assert_numeric_columns("negated expression", [false, false], exp);
      },
    ),
    test_case(
      "a number column is marked in its header and its cells alike",
      `Quick,
      () => {
        module H = Virtual_dom_test_helpers.Node_helpers;
        let exp =
          elaborate_and_find_list(
            {|type Row = (name=String, score=Int) in
              let t : [Row] = [("a", 1), ("b", -20)] in t|},
          );
        let info: ProjectorBase.info = {
          id: Id.mk(),
          syntax: [],
          statics: None,
          dynamics: None,
          statics_at: _ => None,
          dynamics_at: _ => None,
          elaborated: Some(exp),
          utility: ProjectorInfo.utility_shown,
        };
        let table =
          TableProj.M.view({
            model: fst(TableProj.M.init(Exp(exp), []) |> Option.value_exn),
            info,
            local: _ => Ui_effect.Ignore,
            parent: _ => Ui_effect.Ignore,
            view_seg:
              (
                ~background as _=?,
                ~classes as _=?,
                ~text_only as _=?,
                ~bare as _=?,
                _,
                _,
              ) => Virtual_dom.Vdom.Node.none,
            splice_view: _ => Virtual_dom.Vdom.Node.none,
            splice_size: _ => Util.Size.zero,
            splices: [],
            status: {
              kind: Table,
              sort: Exp,
              editor_active: true,
              indication: None,
              selected: false,
              error: false,
              warning: false,
            },
            core_settings: Language.CoreSettings.on,
          }).
            inline
          |> H.unsafe_convert_exn;
        let numeric = tag =>
          H.select(table, ~selector="tr " ++ tag)
          |> List.map(~f=H.has_class(~cls="numeric"));
        check(list(bool), "header", [false, true], numeric("th"));
        check(
          list(bool),
          "cells",
          [false, true, false, true],
          numeric("td"),
        );
      },
    ),
    test_case(
      "a heading is drawn and counted as code writes its label",
      `Quick,
      () => {
        let exp =
          elaborate_and_find_list(
            "let t = [(total=1, `unit price`=2, `let`=3)] in t",
          );
        let info: ProjectorBase.info = {
          id: Id.mk(),
          syntax: [],
          statics: None,
          statics_at: _ => None,
          dynamics_at: _ => None,
          dynamics: None,
          elaborated: Some(exp),
          utility: ProjectorInfo.utility_shown,
        };
        let model =
          TableProj.M.init(Exp(exp), [])
          |> Option.map(~f=fst)
          |> Option.value_exn;
        /* what is drawn as a label */
        let drawn = ref([]);
        let _ =
          TableProj.M.view({
            model,
            info,
            local: _ => Ui_effect.Ignore,
            parent: _ => Ui_effect.Ignore,
            view_seg:
              (
                ~background as _=?,
                ~classes as _=?,
                ~text_only as _=?,
                ~bare as _=?,
                sort,
                seg,
              ) => {
              if (Language.Sort.equal(sort, Label)) {
                drawn :=
                  drawn^ @ [ProjectorInfo.utility_shown.seg_to_string(seg)];
              };
              Virtual_dom.Vdom.Node.none;
            },
            splice_view: _ => Virtual_dom.Vdom.Node.none,
            splice_size: _ => Util.Size.zero,
            splices: [],
            status: {
              kind: Table,
              sort: Exp,
              editor_active: true,
              indication: None,
              selected: false,
              error: false,
              warning: false,
            },
            core_settings: Language.CoreSettings.on,
          });
        let headings = ["total", "`unit price`", "`let`"];
        check(list(string), "drawn", headings, drawn^);
        /* Each column is as wide as its heading here, and has 3 of padding;
           the frame has 4 */
        let columns =
          List.fold(headings, ~init=0, ~f=(n, h) =>
            n + String.length(h) + 3
          );
        check(
          int,
          "reserved width",
          columns + 4,
          TableProj.M.placeholder(model, info, _ => Util.Size.zero).horizontal,
        );
      },
    ),
    test_case(
      "a column is as wide as its widest cell is when printed",
      `Quick,
      () => {
        let columns = [
          "[1, 22, 333]",
          "[(1, 2), (-17, 30), (100, 30)]",
          {|["a", "abcdefghijklmnopqrstuvwxyz", "abc"]|},
          "[[1], [1, 2, 3, 4, 5, 6, 7, 8, 9], [77]]",
          "[Some((1, 2)), None, Some((10, 2))]",
          "[((1, 2), 3), ((1, 2), 30), ((10, 20), 3)]",
          "[1, fun x -> x]",
          "[1, string_of_int]",
          "[[1], [fun x -> x, 2]]",
          "[1, ?, 1 / 0, x]",
          "[A, Foo(1), Bar((1, 2))]",
          "[-1, -22]",
          "[(a=1, b=2), (a=1, b=22)]",
          "[(averylongname=1, b=2), (a=1, b=22)]",
          "[1.5, 2., -10.25]",
          "[true, false]",
        ];
        /* values have no Parens: the printer puts them around a tuple */
        module G = Language.IdTagged.FreshGrammar.Exp;
        let bare = [G.int(12345), G.tuple([G.int(1), G.int(2)])];
        let parsed = column =>
          switch (parse_exp(column).term) {
          | ListLit((cells, _)) => (column, cells)
          | _ => fail("not a list: " ++ column)
          };
        List.iter(
          [("bare tuple", bare), ...List.map(columns, ~f=parsed)],
          ~f=((column, cells)) => {
            let printed =
              List.map(cells, ~f=e =>
                ProjectorInfo.utility_shown
                |> ProbeUtil.abbreviated_seg_of(
                     _,
                     TableCore.max_column_length,
                     e,
                   )
                |> snd
              );
            let widths = order =>
              TableCore.column_widths(
                ProjectorInfo.utility_shown,
                List.map(order(cells), ~f=e => [e]),
              );
            let widest = [List.fold(printed, ~init=0, ~f=max)];
            check(list(int), column, widest, widths(Fn.id));
            check(
              list(int),
              column ++ " reversed",
              widest,
              widths(List.rev),
            );
          },
        );
      },
    ),
  ]
  @ splice_tests,
);
