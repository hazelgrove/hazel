open Alcotest;
open Util;
open Haz3lcore;
open Action;

let parse = text => Parser.to_zipper(~root=Exp, text) |> Option.value_exn;
let measure = z =>
  Measured.of_segment(
    Zipper.unselect_and_zip(z),
    Id.Map.empty,
    Id.Map.empty,
  );
let point = z => Zipper.Caret.point(measure(z), z);
let at = (text, row, col) => {
  let z = parse(text);
  Move.to_point(
    ~measured=measure(z),
    ~goal=
      Point.{
        row,
        col,
      },
    z,
  )
  |> Option.value(~default=z);
};
let perform = Test_Editing.perform;
let printed = z => Printer.of_zipper(~holes="", z);
let check_point = (row, col, z) => {
  let p = point(z);
  check(pair(int, int), "caret row/column", (row, col), (p.row, p.col));
};
let run = (name, f) => test_case(name, `Quick, f);
/* Select by character from (row, col) to the goal point */
let select = (text, (row, col), (goal_row, goal_col)) => {
  let z = at(text, row, col);
  Select.to_point(
    ~measured=measure(z),
    ~goal=
      Point.{
        row: goal_row,
        col: goal_col,
      },
    ~chunkiness=ByChar,
    z,
  )
  |> Option.value_exn;
};
/* The selection backing's rows as (row, left column, right column) */
let check_extents = (expected, z) =>
  check(
    list(triple(int, int, int)),
    "highlight extents",
    expected,
    Web.Highlight.selection_rows(
      ~measured=measure(z),
      ~shape_map=Id.Map.empty,
      z,
    )
    |> List.map(~f=(r: Web.Highlight.row_data) =>
         (r.row_num, r.left_col, r.right_col)
       ),
  );
let tests = (
  "MultilineComments",
  [
    run("re-pairing after either deletion is a fresh reading (#3710)", () => {
      let normalized = z =>
        EditingPrelude.holes_before_layout(Zipper.unselect_and_zip(z));
      let example = (prefix, suffix) => {
        let left = prefix ++ "# a ";
        let right = "3 b #" ++ suffix;
        let before = left ++ "#" ++ right;
        let after = left ++ right;
        let col = String.length(left);
        List.iter(
          [(Direction.Left, col + 1), (Right, col)],
          ~f=((side, i)) => {
            let z =
              perform(at(before, 0, i), [Destruct(Local(side, ByChar))]);
            check(
              EditingPrelude.segment,
              after,
              normalized(parse(after)),
              normalized(z),
            );
            check_point(0, col, z);
            let back = perform(z, [Paste("#")]);
            check(
              EditingPrelude.segment,
              before,
              normalized(parse(before)),
              normalized(back),
            );
          },
        );
      };
      example("let y = 1 in ", "\ny");
      if (!QuickAndSlow.is_quick_run) {
        example("fun ", "\nx -> x");
        example("(1 : ", "\nInt)");
        example("type ", "\nT = Int in 1");
      };
      example("module ", "\nM = {} in 1");
      example("case x ", "\n| A => 1 end");
      example("[", "\n1, # c #2# d #\n]");
    }),
    run(
      "removing and restoring a multiline close releases and recaptures code",
      () => {
      let text = "# first\n1 + 2#";
      let z = perform(at(text, 1, 6), [Destruct(Local(Left, ByChar))]);
      check(string, "first line only", "# first\n1 + 2", printed(z));
      check_point(1, 5, z);
      let z = perform(z, [Paste("#")]);
      check(string, "two rows", text, printed(z));
      check_point(1, 6, z);
      check(
        bool,
        "no code",
        true,
        List.is_empty(Segment.tiles(Zipper.zip(z))),
      );
    }),
    run("a comment crossing a fold keeps the source of the fold", () => {
      let text = "# a #^^fold(1)#";
      /* No projector measurements here. Walk to the end of the first
         comment so that both deletions target its closing delimiter. */
      let z =
        perform(parse(text), [Move(Start), Move(Local(Right, ByToken))]);
      let expected = "# a ^^fold(1)#";
      let check_cut = actions => {
        let after = perform(z, actions);
        check(string, "source", expected, printed(after));
        check(
          EditingPrelude.segment,
          "one comment",
          EditingPrelude.holes_before_layout(Zipper.zip(parse(expected))),
          EditingPrelude.holes_before_layout(Zipper.zip(after)),
        );
      };
      check_cut([Destruct(Local(Left, ByChar))]);
      check_cut([
        Move(Local(Left, ByChar)),
        Destruct(Local(Right, ByChar)),
      ]);
    }),
    run("uncomment drops the opening hash and keeps the last character", () => {
      let z = perform(at("#123\n+ 2", 0, 2), [ToggleLineComment]);
      check(string, "code", "123\n+ 2", printed(z));
    }),
    run("parse, print and measure blank and indented lines", () => {
      let text = "let x = 1 in\n  # first\n\n    last # x";
      let z = parse(text);
      check(string, "verbatim", text, printed(z));
      check(int, "rows", 4, Measured.total_rows(measure(z)));
      check_point(3, 12, z);
    }),
    run("all comment positions support clicking and horizontal movement", () => {
      let text = "  # ab\n\n    日本😀 z # 1";
      let z = at(text, 0, 2);
      let expected = [
        (0, 3),
        (0, 4),
        (0, 5),
        (0, 6),
        (1, 0),
        (2, 0),
        (2, 1),
        (2, 2),
        (2, 3),
        (2, 4),
        (2, 6),
        (2, 8),
        (2, 10),
        (2, 11),
        (2, 12),
        (2, 13),
        (2, 14),
      ];
      let _ =
        List.fold(
          expected,
          ~init=z,
          ~f=(z, (row, col)) => {
            let z = Move.by_char(Right, z) |> Option.value_exn;
            check_point(row, col, z);
            check_point(row, col, at(text, row, col));
            z;
          },
        );
      ();
    }),
    run("Enter retains indentation and Backspace joins lines", () => {
      let z = at("  # abc# 1", 0, 7) |> perform(_, [Insert("\n")]);
      check(string, "new line", "  # abc\n  # 1", printed(z));
      check_point(1, 2, z);
      let z = perform(z, [Insert("d"), Destruct(Local(Left, ByChar))]);
      check_point(1, 2, z);
    }),
    run("paste preserves whitespace and linebreaks inside a comment", () => {
      let z = at("# ab# 1", 0, 2) |> perform(_, [Paste("x\n  y\n\nz")]);
      check(string, "paste", "# x\n  y\n\nzab# 1", printed(z));
      check_point(3, 1, z);
    }),
    run("clipboard preprocessing keeps comment rows under their #", () => {
      let text = "let f = fun x ->\n  # first\n    中🙂\n  \n  last #\n  x\nin f(2)";
      let prepared = Parser.prepare_clipboard(parse(""), text);
      check(
        string,
        "code indentation only",
        "let f = fun x ->\n# first\n  中🙂\n\nlast #\nx\nin f(2)",
        prepared,
      );
      let z = perform(parse(""), [Paste(prepared)]);
      check(
        bool,
        "comment rows retained",
        true,
        StringUtil.plain_search("# first\n  中🙂\n\nlast #", printed(z), 0)
        >= 0,
      );
    }),
    run("clipboard fragments inside comments keep leading spaces", () => {
      let z = at("# a# 1", 0, 2);
      let text = "  x\n    y\n  ";
      check(
        string,
        "literal fragment",
        text,
        Parser.prepare_clipboard(z, text),
      );
    }),
    run("source indentation ignores hashes in strings and labels", () => {
      check(
        string,
        "quoted hashes and Windows newlines",
        "let x = \"#\" in\n`#`\n# a\nb #\nx",
        Token.trim_leading_code_whitespace(
          "  let x = \"#\" in\r\n  `#`\r\n  # a\r\n  b #\r\n  x",
        ),
      )
    }),
    run("segment cache distinguishes comment indentation", () => {
      let original = "# a\n  b # 1";
      let changed = "# a\n    b # 1";
      Parser.set_segment_cache(
        Some(Zipper.unselect_and_zip(parse(original))),
        original,
      );
      let cached = Parser.try_segment_paste(changed, parse(""), ~root=Exp);
      check(
        bool,
        "different body must reparse",
        true,
        Option.is_none(cached),
      );
    }),
    run("clicking after a nested comment selection restores its token", () => {
      let text = "let f = fun x ->\n  # first comment\n    a long continuation\n\n    日本語 🙂 café\n  #\n  let y =\n    # short\n    #\n    x + 1\n  in y\nin f(4)";
      let z = at(text, 2, 10);
      let z =
        Select.to_point(
          ~measured=measure(z),
          ~goal=
            Point.{
              row: 4,
              col: 13,
            },
          ~chunkiness=ByChar,
          z,
        )
        |> Option.value_exn;
      let z =
        perform(
          z,
          [AdjustIndent(Right, Always), AdjustIndent(Left, Always)],
        );
      let z =
        perform(
          z,
          [
            Move(
              Point(
                Point.{
                  row: 2,
                  col: 13,
                },
                None,
              ),
            ),
          ],
        );
      check_point(2, 13, z);
      check(string, "comment unchanged", text, printed(z));
    }),
    run("clicking beyond blank and short comment lines clamps to the row", () => {
      let text = "1 # first\n  longer continuation\n\n  短🙂\n#\n2 # another\n  comment #";
      List.iter(
        ~f=
          extra_rows => {
            let initial = parse(text);
            let segment = Zipper.unselect_and_zip(initial);
            let measured =
              Measured.of_segment(
                segment,
                Id.Map.empty,
                Id.Map.singleton(
                  Piece.id(List.hd_exn(segment)),
                  extra_rows,
                ),
              );
            List.iter(
              ~f=
                ((row, col)) => {
                  let z =
                    Move.to_point(
                      ~measured,
                      ~goal=
                        Point.{
                          row: row + extra_rows,
                          col: 80,
                        },
                      initial,
                    )
                    |> Option.value_exn;
                  let p = Zipper.Caret.point(measured, z);
                  check(
                    pair(int, int),
                    "nearest position on clicked row",
                    (row + extra_rows, col),
                    (p.row, p.col),
                  );
                  check(
                    string,
                    "text unchanged",
                    printed(initial),
                    printed(z),
                  );
                },
              [(1, 21), (2, 0), (3, 6), (4, 1)],
            );
          },
        [0, 1, 2],
      );
    }),
    run("Home/End stop at internal comment linebreaks", () => {
      let z = at("# first\n  second\nthird # 1", 1, 4);
      check_point(1, 0, perform(z, [Move(Line(Left))]));
      check_point(1, 8, perform(z, [Move(Line(Right))]));
    }),
    run("vertical movement stays within comment", () => {
      let z = at("# first\n second\n third # 1", 0, 3);
      let z =
        Move.vertical(
          ~measured=measure(z),
          ~col_target=3,
          ~refractor_rows=Id.Map.empty,
          Down,
          z,
        )
        |> Option.value_exn;
      check_point(1, 3, z);
    }),
    run("multiline selection hugs the text, deletes exact characters", () => {
      let z = at("# first\n  second\nthird # 1", 0, 3);
      let z =
        Select.to_point(
          ~measured=measure(z),
          ~goal=
            Point.{
              row: 1,
              col: 5,
            },
          ~chunkiness=ByChar,
          z,
        )
        |> Option.value_exn;
      check(
        string,
        "copied text",
        "irst\n  sec",
        Insert.selected_text("#", z),
      );
      check_extents([(0, 3, 7), (1, 2, 5)], z);
      let z = perform(z, [Destruct(Local(Left, ByChar))]);
      check(string, "deleted", "# fond\nthird # 1", printed(z));
    }),
    run("a selection ending in comment indentation is not inverted", () => {
      let text = "# first\n  second\nthird # 1";
      check_extents(
        [(0, 3, 7), (1, 0, 1)],
        select(text, (0, 3), (1, 1)),
      );
      check_extents(
        [(0, 3, 7), (1, 0, 2)],
        select(text, (0, 3), (1, 2)),
      );
      check_extents(
        [(0, 3, 7), (1, 0, 0)],
        select(text, (0, 3), (1, 0)),
      );
    }),
    run("a selection ending on an empty comment line is not inverted", () => {
      let text = "1 + # a\n\n  b # 2";
      check_extents(
        [(0, 5, 7), (1, 0, 0)],
        select(text, (0, 5), (1, 0)),
      );
    }),
    run("a blank row inside a selection bridges its clipped neighbours", () => {
      /* Bridged before clipping, row 1 spanned 4-5, from the unclipped
       * rows 0-7 and 2-5, and floated off the clipped rows 5-7 and 0-1 */
      let text = "1 + # a\n\n  b # 2";
      check_extents(
        [(0, 5, 7), (1, 0, 7), (2, 0, 1)],
        select(text, (0, 5), (2, 1)),
      );
      check_extents(
        [(0, 5, 7), (1, 2, 7), (2, 2, 4)],
        select(text, (0, 5), (2, 4)),
      );
    }),
    run("a selection starting past a bridged blank row is not inverted", () =>
      check_extents(
        [(1, 5, 6), (2, 2, 3)],
        select("# a\n      \n  b # 1", (1, 5), (2, 3)),
      )
    ),
    run("a selection ending on a whitespace-only row draws its whitespace", () =>
      check_extents(
        [(0, 1, 3), (1, 0, 3)],
        select("# a\n      \n  b # 1", (0, 1), (1, 3)),
      )
    ),
    run("wrap multiline selection as one block", () => {
      let z = parse("1 +\n2") |> Select.all |> perform(_, [Insert("#")]);
      check(string, "block", "#1 +\n2#", printed(z));
    }),
    run("indent and dedent the current comment row only", () => {
      let text = "  # first\n  second\n    third # 1";
      let z = at(text, 1, 5) |> perform(_, [AdjustIndent(Right, Always)]);
      check(
        string,
        "indent",
        "  # first\n    second\n    third # 1",
        printed(z),
      );
      check_point(1, 7, z);
      let z = perform(z, [AdjustIndent(Left, Always)]);
      check(string, "dedent", text, printed(z));
      check_point(1, 5, z);
    }),
    run("indent a selection across comment and code rows", () => {
      let text = "# a\n  b #\n1";
      let z =
        parse(text)
        |> Select.all
        |> perform(_, [AdjustIndent(Right, Always)]);
      check(string, "indent all", "  # a\n    b #\n  1", printed(z));
      let z = perform(z, [AdjustIndent(Left, Always)]);
      check(string, "dedent all", text, printed(z));
    }),
    run("whole-block indentation preserves list layout and blank lines", () => {
      let text = "# Notes\n  - first\n    detail\n\n  - second\n#";
      let z =
        parse(text)
        |> Select.all
        |> perform(_, [AdjustIndent(Right, Always)]);
      check(
        string,
        "relative indentation",
        "  # Notes\n    - first\n      detail\n  \n    - second\n  #",
        printed(z),
      );
      let z = perform(z, [AdjustIndent(Left, Always)]);
      check(string, "exact reversal including blank line", text, printed(z));
    }),
    run("indent keeps a partial selection inside a comment", () => {
      let text = "# a\n  second\nthird # 1";
      let z = at(text, 1, 4);
      let z =
        Select.to_point(
          ~measured=measure(z),
          ~goal=
            Point.{
              row: 2,
              col: 3,
            },
          z,
        )
        |> Option.value_exn;
      let z = perform(z, [AdjustIndent(Right, Always)]);
      check(
        string,
        "indent rows",
        "# a\n    second\n  third # 1",
        printed(z),
      );
      check_point(2, 5, z);
      check(
        string,
        "selection",
        "cond\n  thi",
        Insert.selected_text("#", z),
      );
    }),
    run("toggle from an interior row unwraps the entire comment", () => {
      let z = at("#1 +\n2#", 1, 1) |> perform(_, [ToggleLineComment]);
      check(string, "uncommented", "1 +\n2", printed(z));
    }),
    run(
      "toggle just before a multiline comment unwraps the entire comment", () => {
      let z = at("#1 +\n2# + 3", 0, 0) |> perform(_, [ToggleLineComment]);
      check(string, "at row start", "1 +\n2 + 3", printed(z));
      let text = "let f = fun x ->\n  #1 +\n  2# in f";
      let z = at(text, 1, 2) |> perform(_, [ToggleLineComment]);
      check(
        string,
        "after indentation",
        "let f = fun x ->\n  1 +\n  2 in f",
        printed(z),
      );
    }),
    run("uncommenting does not indent continuation rows twice", () => {
      let text = "let f = fun x ->\n  #1 +\n  2# in f";
      let z = at(text, 1, 4) |> perform(_, [ToggleLineComment]);
      check(
        string,
        "continuation keeps its indent",
        "let f = fun x ->\n  1 +\n  2 in f",
        printed(z),
      );
    }),
    run("toggle before the indent of a multiline comment unwraps it", () => {
      let text = "let f = fun x ->\n  #1 +\n  2# in f";
      let z = at(text, 1, 0) |> perform(_, [ToggleLineComment]);
      check(
        string,
        "row start of indented comment",
        "let f = fun x ->\n  1 +\n  2 in f",
        printed(z),
      );
      /* Rows after the first take auto-indent, so compare without spaces */
      let unspaced = z =>
        String.filter(printed(z), ~f=c => !Char.equal(c, ' '));
      let z = at("  #a\nb# + 1", 0, 1) |> perform(_, [ToggleLineComment]);
      check(string, "inside leading indent", "a\nb+1", unspaced(z));
      let z = at("  #a\nb#", 0, 0) |> perform(_, [ToggleLineComment]);
      check(string, "comment at end of buffer", "a\nb", unspaced(z));
      let z = at("#a\nb#", 1, 2) |> perform(_, [ToggleLineComment]);
      check(string, "after the closing delimiter", "a\nb", unspaced(z));
    }),
    run("uncommenting selected comment rows keeps row indent", () => {
      let uncomment = (text, col) => {
        let z = at(text, 1, 2);
        Select.to_point(
          ~measured=measure(z),
          ~goal=
            Point.{
              row: 2,
              col,
            },
          z,
        )
        |> Option.value_exn
        |> perform(_, [ToggleLineComment])
        |> printed;
      };
      let expected = "let f = fun x ->\n  1 +\n  2\n  in f";
      check(
        string,
        "multiline comment",
        expected,
        uncomment("let f = fun x ->\n  #1 +\n  2#\n  in f", 4),
      );
      check(
        string,
        "one comment per row",
        expected,
        uncomment("let f = fun x ->\n  #1 +#\n  #2#\n  in f", 5),
      );
    }),
    run("Cmd+Backspace after a multiline comment stays on its last row", () => {
      let z =
        at("let x = 1 in # first\n  second # + 2", 1, 14)
        |> perform(_, [Destruct(Line(Left))]);
      check(string, "row 0 kept", "let x = 1 in # first\n#2", printed(z));
      let z =
        at("# first\n  second #", 1, 10)
        |> perform(_, [Destruct(Line(Left))]);
      check(string, "caret after closing #", "# first\n#", printed(z));
    }),
    run(
      "Cmd+Backspace after an empty final comment row keeps the deletion", () => {
      let z =
        perform(
          parse("# first\n# + 2"),
          [Move(End), Destruct(Line(Left))],
        );
      check(string, "only the comment remains", "# first\n#", printed(z));
      check_point(1, 1, z);
    }),
    run("Cmd+Backspace on a continuation row stops at the row start", () => {
      let z =
        at("# first\n  second third # 1", 1, 10)
        |> perform(_, [Destruct(Line(Left))]);
      check(string, "row prefix deleted", "# first\nhird # 1", printed(z));
      check_point(1, 0, z);
    }),
    run("joining an internal newline preserves the closing delimiter", () => {
      let z =
        at("#first\nsecond# 1", 1, 0)
        |> perform(_, [Destruct(Local(Left, ByChar))]);
      check(string, "joined", "#firstsecond# 1", printed(z));
      check_point(0, 6, z);
    }),
    run("selection entirely on a continuation line clips earlier rows", () => {
      let z = at("# first\n  second\nthird # 1", 1, 3);
      let z =
        Select.to_point(
          ~measured=measure(z),
          ~goal=
            Point.{
              row: 1,
              col: 6,
            },
          z,
        )
        |> Option.value_exn;
      check_extents([(1, 3, 6)], z);
    }),
    run("backspace reverses Enter's comment indent in one action", () => {
      let settings = {
        ...Test_Editing.default_settings,
        indentation_ux: true,
      };
      let text = "  # first# 1";
      let z = at(text, 0, 9) |> perform(~settings, _, [Insert("\n")]);
      check_point(1, 2, z);
      let z = perform(~settings, z, [Destruct(Local(Left, ByChar))]);
      check(string, "undo newline", text, printed(z));
      check_point(0, 9, z);
    }),
    run("shift backspace dedents a comment continuation boundary", () => {
      let z =
        at("# first\n  second# 1", 1, 2)
        |> perform(_, [AdjustIndent(Left, AtBoundary)]);
      check(string, "dedented", "# first\nsecond# 1", printed(z));
      check_point(1, 0, z);
    }),
    run("CRLF paste uses the same normalization inside a comment", () => {
      let z = parse("") |> perform(_, [Paste("# first\r\nsecond # 1")]);
      check(string, "LF", "# first\nsecond # 1", printed(z));
    }),
    run("lexer tracks line and column after multiline comments", () => {
      let lexbuf = Lexing.from_string("# first\r\nsecond\nlast # 1");
      MenhirParser.Lexer.reset();
      let _ = FastParse.token(lexbuf);
      let p = Lexing.lexeme_start_p(lexbuf);
      check(
        pair(int, int),
        "token position",
        (3, 7),
        (p.pos_lnum, p.pos_cnum - p.pos_bol),
      );
    }),
    run(
      "a newline after the closing delimiter remains outside the comment", () => {
      check(
        bool,
        "no trailing newline token",
        false,
        Token.is_comment("# closed #\n"),
      );
      let z = parse("# closed #\n1");
      let has_linebreak =
        List.exists(~f=Piece.is_linebreak, Zipper.unselect_and_zip(z));
      check(bool, "separate newline", true, has_linebreak);
      check_point(1, 1, z);
    }),
    run("reserved projector rows precede a comment continuation", () => {
      let z = parse("1 # first\nsecond # + 2");
      let segment = Zipper.unselect_and_zip(z);
      let id = Piece.id(List.hd_exn(segment));
      let measured =
        Measured.of_segment(segment, Id.Map.empty, Id.Map.singleton(id, 2));
      let z =
        Move.to_point(
          ~measured,
          ~goal=
            Point.{
              row: 3,
              col: 4,
            },
          z,
        )
        |> Option.value_exn;
      let p = Zipper.Caret.point(measured, z);
      check(
        pair(int, int),
        "caret after reserved rows",
        (3, 4),
        (p.row, p.col),
      );
      check(int, "rendered rows", 4, Measured.total_rows(measured));
    }),
    run("Format moves continuation rows with their first row", () => {
      let text = "let f = fun x ->\n# note one\nnote two #\nx + 1 in f(1)";
      let indented = "let f = fun x ->\n  # note one\n  note two #\n  x + 1 in f(1)";
      let format = (f, text) =>
        perform(parse(text), [Format(f)]) |> printed;
      check(string, "Indent", indented, format(Indent, text));
      check(string, "Spacing", indented, format(Spacing, text));
      check(
        string,
        "Pretty",
        "let f = fun x ->\n  # note one\n  note two #\n  x + 1 in\nf(1)",
        format(Pretty, text),
      );
      check(
        string,
        "a comment opening on another's last row moves too",
        "let f = fun x ->\n  # a\n  b # # c\n  d #\n  x in f",
        format(Indent, "let f = fun x ->\n# a\nb # # c\nd #\nx in f"),
      );
      check(
        string,
        "rows left of the new column stop at column 0",
        "let f = fun x ->\n  # a\nb\nc #\n  x in f",
        format(Indent, "let f = fun x ->\n      # a\n  b\n c #\nx in f"),
      );
      let z = at(text, 2, 5) |> perform(_, [Format(Indent)]);
      check_point(2, 7, z);
    }),
    run("auto-reindent moves continuation rows with their first row", () => {
      let settings = {
        ...Test_Editing.default_settings,
        auto_reindent: true,
      };
      let z =
        Test_Editing.perform(
          ~settings,
          at("(\n# a\nb #\n1", 3, 1),
          [Insert(")")],
        );
      check(string, "completion", "(\n  # a\n  b #\n  1)", printed(z));
      let z =
        Test_Editing.perform(
          ~settings,
          at("let f = fun x ->\n  x in f", 1, 2),
          [Paste("let y = 1 in\n# a\nb #\ny in ")],
        );
      check(
        string,
        "pasted lines",
        "let f = fun x ->\n  let y = 1 in\n  # a\n  b #\n  y in x in f",
        printed(z),
      );
    }),
    run("CLI format moves continuation rows with their first row", () => {
      /* Cli.format_hazel: strip code indentation, parse, prettify */
      let cli_format = text => {
        let text =
          String.split(Token.trim_leading_code_whitespace(text), ~on='\n')
          |> List.map(~f=String.rstrip)
          |> String.concat(~sep="\n");
        Zipper.unselect_and_zip(~erase_buffer=true, parse(text))
        |> PrettySegment.prettify
        |> Printer.of_segment(~holes="");
      };
      check(
        string,
        "reindented",
        "let f = fun x ->\n  # note one\n    note two #\n  x + 1 in\nf(1)",
        cli_format(
          "let f = fun x ->\n      # note one\n        note two #\n  x + 1 in f(1)",
        ),
      );
    }),
    run("copy and paste keep continuation rows under the opening #", () => {
      let source = "let y = 1 in\n  # a\n  b #\ny";
      let z = at(source, 1, 2);
      let z =
        Select.to_point(
          ~measured=measure(z),
          ~goal=
            Point.{
              row: 2,
              col: 5,
            },
          z,
        )
        |> Option.value_exn;
      let Printer.{ segment, text, _ } =
        Printer.copied(~holes="", ~shown=false, z);
      check(string, "clipboard", "# a\nb #", text);
      let expected = "let z = 1 in # a\n             b #z";
      let target = at("let z = 1 in z", 0, 13);
      let pasted =
        perform(target, [Paste(Parser.prepare_clipboard(target, text))]);
      check(string, "text paste", expected, printed(pasted));
      Parser.set_segment_cache(Some(segment), text);
      let pasted = perform(target, [Paste(text)]);
      Parser.set_segment_cache(None, "");
      check(string, "segment paste", expected, printed(pasted));
    }),
    run("copying part of an indented comment trims the shifted rows", () => {
      /* the clipboard moves the comment's rows left with its `#`, so the
         selection's inner ends must be found in the shifted text */
      let source = "x +\n  # a\n  b\n  c #\n  y";
      let copy = ((row, col), (row', col')) => {
        let z = at(source, row, col);
        let z =
          Select.to_point(
            ~measured=measure(z),
            ~goal=
              Point.{
                row: row',
                col: col',
              },
            ~chunkiness=ByChar,
            z,
          )
          |> Option.value_exn;
        Printer.copied(~holes="", ~shown=false, z).text;
      };
      check(
        string,
        "ends on a continuation row",
        " a\nb",
        copy((1, 3), (2, 3)),
      );
      check(
        string,
        "starts on a continuation row",
        "b\nc #\n  y",
        copy((2, 2), (4, 3)),
      );
    }),
    run("Cmd+/ on a mixed row ending inside a comment stays valid", () => {
      /* the line selection stops at the comment's internal linebreak */
      List.iter(
        [
          ("1 + # first\nsecond #\n2", 0),
          ("1 + # first\nsecond #\n2", 6),
          ("1 + # first\nsecond # + 2", 0),
          ("1 + # first\nsecond #", 0),
        ],
        ~f=((text, col)) => {
          let z = at(text, 0, col) |> perform(_, [ToggleLineComment]);
          check(string, "unchanged", text, printed(z));
          check_point(0, 11, z);
          let z = perform(z, [Insert("x")]);
          check_point(0, 12, z);
        },
      );
      let text = "let x = 1 in # first\nsecond #\nx";
      let z = at(text, 0, 0);
      let z =
        Select.to_point(
          ~measured=measure(z),
          ~goal=
            Point.{
              row: 0,
              col: 3,
            },
          z,
        )
        |> Option.value_exn
        |> perform(_, [ToggleLineComment]);
      check(string, "selection", text, printed(z));
      check_point(0, 20, z);
    }),
    run("Cmd+/ on a blank row inside a comment unwraps it", () => {
      let unspaced = z =>
        String.filter(printed(z), ~f=c => !Char.equal(c, ' '));
      let z =
        at("# first\n\nthird #", 1, 0) |> perform(_, [ToggleLineComment]);
      check(string, "top level", "first\n\nthird", unspaced(z));
      let z =
        at("let f = fun x ->\n  #1 +\n\n  2# in f", 2, 0)
        |> perform(_, [ToggleLineComment]);
      check(string, "indented", "letf=funx->\n1+\n\n2inf", unspaced(z));
    }),
    run("Cmd+Backspace on a comment's first row keeps its opening #", () => {
      let delete = (text, row, col) =>
        at(text, row, col) |> perform(_, [Destruct(Line(Left))]);
      let z = delete("1 +\n  # first\n  second #", 1, 6);
      check(string, "indented", "1 +\n  #rst\n  second #", printed(z));
      check_point(1, 3, z);
      let z = perform(z, [Destruct(Line(Left))]);
      check(string, "then the indent", "1 +\n#rst\n  second #", printed(z));
      let z = delete("let x = 1 in # first\n  second #", 0, 17);
      check(
        string,
        "after code",
        "let x = 1 in #rst\n  second #",
        printed(z),
      );
      /* `+` has no left operand here, so a hole precedes it: `# c` opens at
         column 9 */
      let text = "# a\n  b # + # c\n  d #";
      let z = delete(text, 1, 11);
      check(string, "chained", "# a\n  b # + #c\n  d #", printed(z));
      let z = delete(text, 1, 10);
      check(string, "just after #", "# a\n## c\n  d #", printed(z));
    }),
    run("Cmd+Backspace deletes a selection that ends inside a comment", () => {
      let selected =
        at("1 + # first\nsecond #\n2", 0, 0)
        |> (
          z =>
            Select.to_point(
              ~measured=measure(z),
              ~goal=
                Point.{
                  row: 0,
                  col: 8,
                },
              z,
            )
        )
        |> Option.value_exn;
      let after = by => printed(perform(selected, [Destruct(by)]));
      check(
        string,
        "as Backspace does, not the row up to the focus",
        after(Local(Left, ByChar)),
        after(Line(Left)),
      );
    }),
    run("uncommenting juxtaposed rows adds holes, not spaces", () => {
      /* `a b 1` needs operator holes, which print as spaces. Like typing or
         parsing the same text, the toggle adds holes rather than space
         pieces, though the holes can sit on either side of a newline */
      let shape = z =>
        Zipper.unselect_and_zip(z)
        |> List.map(~f=(p: Piece.t) =>
             switch (p) {
             | Grout({ shape: Concave, _ }) => "_"
             | _ => Option.value(Piece.token_of(p), ~default="?")
             }
           )
        |> String.concat;
      List.iter(
        [0, 1],
        ~f=col => {
          let z =
            at("#a\nb#\n1", 0, col) |> perform(_, [ToggleLineComment]);
          check(string, "no space pieces", "a\n_b_\n1", shape(z));
        },
      );
      check(string, "parsed", "a\n_b\n_1", shape(parse("a\nb\n1")));
    }),
    Test_FastParse.verbatim(
      "fast parse keeps multiline comment",
      "let x = # a\n\n  b # 1 in x",
    ),
    Test_FastParse.semantic(
      "fast and typing parsers agree on multiline comment",
      "let x = # a\n\n  b # 1 in x",
    ),
  ],
);
