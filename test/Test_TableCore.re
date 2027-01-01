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
      "the same row is named in the scope where it is shown",
      `Quick,
      () => {
        open Language;
        let src = "let id@<a>(x:a)=x in type T=Int in let f=id@<T> in type T=Bool in f";
        let (statics, elab) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp(src),
          );
        let cell =
          switch (elab.term) {
          | Let(_, _, { term: Let(_, cell, _), _ }) => cell
          | _ => fail(Exp.show(elab))
          };
        let value = ([Some("x")], [[cell]]);
        let info_at = x => {
          let use =
            Id.Map.data(statics)
            |> List.find_exn(
                 ~f=
                   fun
                   | Info.InfoExp({ user_term: { term: Var(y), _ }, _ }) =>
                     String.equal(x, y)
                   | _ => false,
               );
          let p: Piece.projector = {
            id: Info.id_of(use),
            kind: Probe,
            model: "",
            syntax:
              Secondary({
                id: Id.invalid,
                content: Whitespace(""),
              }),
          };
          ProjectorInfo.mk_info(
            ~show_implicit_quantifiers=true,
            p,
            ~sample_focus=Sample.Focus.init,
            ~statics,
            ~dynamics=Id.Map.empty,
            ~elaborated=None,
          );
        };
        let render = x => {
          let info = info_at(x);
          module H = Virtual_dom_test_helpers.Node_helpers;
          let view_seg = (_, seg) =>
            Virtual_dom.Vdom.Node.text(info.utility.seg_to_string(seg));
          TableRenderer.render(
            ~scope="test",
            ~max_rows=None,
            ~editor_active=false,
            ~read_only=false,
            ~info,
            ~exp=cell,
            ~value,
            ~view_seg,
            ~model=(),
            ~local=_ => Ui_effect.Ignore,
            ~parent=_ => Ui_effect.Ignore,
            ~sort=Pat,
            (),
          )
          |> H.unsafe_convert_exn
          |> H.select(~selector="td")
          |> List.map(~f=H.inner_text);
        };
        check(list(string), "T in scope", ["id @< T >"], render("id"));
        check(list(string), "T shadowed", ["id @< Int >"], render("f"));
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
          elaborated: Some(exp),
          program_value: false,
          utility: ProjectorInfo.utility_shown,
        };
        let table =
          TableProj.M.view({
            model: TableProj.M.init(Exp(exp)) |> Option.value_exn,
            info,
            local: _ => Ui_effect.Ignore,
            parent: _ => Ui_effect.Ignore,
            view_typ: ProjectorStubs.view_typ,
            view_seg: ProjectorStubs.view_seg,
            status: {
              kind: Table,
              sort: Exp,
              editor_active: true,
              indication: None,
              selected: false,
              error: false,
              warning: false,
              read_only: false,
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
          dynamics: None,
          elaborated: Some(exp),
          program_value: false,
          utility: ProjectorInfo.utility_shown,
        };
        let model = TableProj.M.init(Exp(exp)) |> Option.value_exn;
        /* what is drawn as a label */
        let drawn = ref([]);
        let _ =
          TableProj.M.view({
            model,
            info,
            local: _ => Ui_effect.Ignore,
            parent: _ => Ui_effect.Ignore,
            view_typ: ProjectorStubs.view_typ,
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
            status: {
              kind: Table,
              sort: Exp,
              editor_active: true,
              read_only: false,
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
          TableProj.M.placeholder(model, info).horizontal,
        );
      },
    ),
    test_case("unequal row lengths cannot reach table sizing", `Quick, () =>
      check(
        bool,
        "ragged table",
        true,
        Option.is_none(
          TableCore.parse_table(parse_exp("[(a=1, b=2), (a=3)]")),
        ),
      )
    ),
    test_case(
      "a column is as wide as its widest cell is when printed",
      `Quick,
      () => {
        let columns = [
          "[1, 22, 333]",
          "[1234, x |> f]",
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
    test_case(
      "parse_table short-circuits on non-row elements and header mismatches",
      `Quick,
      () => {
        module G = Language.IdTagged.FreshGrammar.Exp;
        module T = Language.IdTagged.FreshGrammar.Typ;
        let ascribed_row = (label, n) =>
          G.asc(
            G.tuple_entries([G.labeled(label, G.int(n))]),
            T.prod_entries([T.labeled(label, T.int())]),
          );
        let non_row_first =
          G.list_lit(
            ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
            [G.int(1), ...List.init(200, ~f=n => ascribed_row("x", n))],
          );
        let before = Language.IdTagged.built^;
        check(
          bool,
          "non-row list returns None",
          true,
          Option.is_none(TableCore.parse_table(non_row_first)),
        );
        check(
          int,
          "stops at first non-row without normalizing trailing rows",
          0,
          Language.IdTagged.built^ - before,
        );
        let mismatched = tail_len =>
          G.list_lit(
            ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
            [
              ascribed_row("x", 0),
              ascribed_row("y", 1),
              ...List.init(tail_len, ~f=n => ascribed_row("x", n + 2)),
            ],
          );
        let built_for = exp => {
          let before = Language.IdTagged.built^;
          check(
            bool,
            "mismatched headers return None",
            true,
            Option.is_none(TableCore.parse_table(exp)),
          );
          Language.IdTagged.built^ - before;
        };
        check(
          int,
          "stops at first header mismatch regardless of tail length",
          built_for(mismatched(5)),
          built_for(mismatched(200)),
        );
      },
    ),
  ],
);
