open Alcotest;
open Haz3lcore;

/* One string per drawn row: "row origin_col-last_col left/right" */
let rows = (seg: Segment.t): list(string) => {
  let measured =
    Measured.of_segment(seg, ProjectorCore.Shape.Map.empty, Id.Map.empty);
  let tip: option(Nib.Shape.t) => string =
    fun
    | None => "none"
    | Some(Convex) => "convex"
    | Some(Concave(_)) => "concave";
  Web.Highlight.rows_of_segment(
    ~measured,
    ~shape_map=ProjectorCore.Shape.Map.empty,
    ~shape_init=Some(Convex),
    seg,
  )
  |> List.map(~f=((m: Measured.measurement, (l, r))) =>
       sprintf(
         "%d %d-%d %s/%s",
         m.origin.row,
         m.origin.col,
         m.last.col,
         tip(l),
         tip(r),
       )
     );
};

let parse = (s: string): Segment.t =>
  switch (Parser.to_segment(s, ~root=Exp)) {
  | Some(seg) => seg
  | None => fail("Failed to parse: " ++ s)
  };

let draw = (seg, measured) =>
  Web.Highlight.rows_of_segment(
    ~measured,
    ~shape_map=ProjectorCore.Shape.Map.empty,
    ~shape_init=Some(Convex),
    seg,
  );

/* A visible expression loses its highlight when its measurements go away. */
let unmeasured_draws_nothing = exp => {
  let seg = parse("1 + " ++ ReadBack.defensive_print(exp));
  let measured =
    Measured.of_segment(seg, ProjectorCore.Shape.Map.empty, Id.Map.empty);
  (
    !List.is_empty(draw(seg, measured))
    || QCheck.Test.fail_report("missing control highlight")
  )
  && (
    List.is_empty(draw(seg, Measured.empty))
    || QCheck.Test.fail_report("unmeasured_draws_nothing")
  );
};

let highlight_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    "unmeasured expressions draw nothing",
    QCheck_Util.arb_exp_full(~size=2, ~fuel=2, ()),
    unmeasured_draws_nothing,
  );

/* The third piece in both fixtures contains the newline. */
let without_middle = seg => {
  /* Lay out the same text under a different id, so that its rows
     still count but the original piece has no measurement. */
  let measured =
    List.mapi(seg, ~f=(i, p) =>
      if (i != 2) {
        p;
      } else {
        switch (p) {
        | Piece.Secondary(w) =>
          Piece.Secondary({
            ...w,
            id: Id.mk(),
          })
        | Tile(t) =>
          Tile({
            ...t,
            id: Id.mk(),
          })
        | Grout(_)
        | Projector(_) => fail("expected comment or parentheses")
        };
      }
    );
  Measured.of_segment(measured, Id.Map.empty, Id.Map.empty);
};

/* Losing a multiline piece leaves each surviving span on its physical row. */
let surviving_rows = ((a, b)) => {
  let a = Int.to_string(a);
  let b = Int.to_string(b);
  List.for_all(
    [("#(\n)#", 2, 2), ("(\n2)+", 2, 3)],
    ~f=((middle, start, suffix)) => {
      let text = a ++ "+" ++ middle ++ b;
      let seg = parse(text);
      let spans =
        draw(seg, without_middle(seg))
        |> List.map(~f=((m: Measured.measurement, _)) =>
             ((m.origin.row, m.origin.col), (m.last.row, m.last.col))
           );
      let finish = suffix + String.length(b);
      Poly.equal(
        spans,
        [
          ((0, 0), (0, String.length(a) + 1)),
          ((1, start), (1, finish)),
        ],
      )
      || QCheck.Test.fail_reportf("surviving_rows: %s", text);
    },
  );
};

let partial_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=80,
    "missing multiline pieces preserve surviving row coordinates",
    QCheck.pair(QCheck.int_bound(999), QCheck.int_bound(999)),
    surviving_rows,
  );

/* Selecting a literal covers exactly the columns occupied by its text. */
let literal_columns = lines => {
  let literal = "\"" ++ String.concat(~sep="\n", lines) ++ "\"";
  let text = "let b = " ++ literal ++ " in b";
  let spans =
    String.split(literal, ~on='\n')
    |> List.mapi(~f=(i, line) => {
         let start = i == 0 ? 8 : 0;
         (i, start, start + Token.columns(line));
       });
  let (row, _, col) = List.last_exn(spans);
  Test_MultilineComments.check_extents(
    spans,
    Test_MultilineComments.select(text, (0, 8), (row, col)),
  );
  true;
};

let literals = {
  open QCheck.Gen;
  let line =
    list_size(int_bound(12), oneof_list(["r", " ", "x", "日"]))
    |> map(String.concat(~sep=""));
  QCheck.make(
    ~print=QCheck.Print.list(QCheck.Print.string),
    list_size(int_range(2, 5), line),
  );
};

let tests = (
  "Highlight",
  QuickAndSlow.law(
    ~quick=6,
    ~count=80,
    "A selected string covers its literal columns",
    literals,
    literal_columns,
  )
  @ [
    test_case(
      "A multiline literal keeps its columns and adjoining code", `Quick, () =>
      check(
        list(string),
        "rows",
        ["0 0-12 convex/none", "1 0-10 none/convex"],
        rows(parse("let b = \"red\nblue\" in b")),
      )
    ),
    test_case("Unmeasured pieces draw no rows", `Quick, () =>
      List.iter(["1", "^^fold(1)", " ", "1 +", "#( a\nb )#"], ~f=text =>
        check(
          int,
          text,
          0,
          Web.Highlight.rows_of_segment(
            ~measured=Measured.empty,
            ~shape_map=ProjectorCore.Shape.Map.empty,
            ~shape_init=Some(Convex),
            parse(text),
          )
          |> List.length,
        )
      )
    ),
    test_case("Indented rows start at their first token", `Quick, () =>
      check(
        list(string),
        "rows",
        [
          "0 0-32 convex/concave",
          "1 2-19 convex/concave",
          "2 4-10 convex/convex",
          "3 2-3 concave/convex",
          "4 0-1 concave/convex",
        ],
        rows(
          parse(
            "map([[1, 2], [3, 4]], fun row ->
  map(row, fun n ->
    n * 10
  )
)",
          ),
        ),
      )
    ),
    test_case("Blank rows span the rows around them", `Quick, () =>
      check(
        list(string),
        "rows",
        [
          "0 0-17 convex/concave",
          "1 2-14 convex/concave",
          "2 2-14 none/none",
          "3 2-14 convex/concave",
          "4 2-3 none/none",
          "5 2-3 convex/convex",
          "6 0-1 concave/convex",
        ],
        rows(
          parse(
            "map([1], fun n ->\n  let m = n in\n  \n  let k = m in\n\n  k\n)",
          ),
        ),
      )
    ),
    test_case(
      "Comment rows skip indentation; empty ones are bridged", `Quick, () =>
      check(
        list(string),
        "rows",
        [
          "0 0-12 convex/concave",
          "1 2-10 none/none",
          "2 4-8 none/none",
          "3 4-8 none/none",
          "4 4-8 none/none",
          "5 2-4 none/none",
          "6 2-3 convex/convex",
        ],
        rows(
          parse("let f = 1 in\n  #( first\n    cont\n\n    more\n  )#\n  f"),
        ),
      )
    ),
    test_case("Comment rows bridge like code rows", `Quick, () =>
      check(
        list(string),
        "rows",
        [
          "0 0-6 convex/none",
          "1 2-6 none/none",
          "2 2-6 none/none",
          "3 0-3 concave/convex",
        ],
        rows(parse("1 #( a\n\n  b )#\n+ 2")),
      )
    ),
    test_case(
      "Whitespace-only first and last rows keep their extent", `Quick, () =>
      check(
        list(string),
        "rows",
        ["0 0-2 concave/none", "1 2-3 convex/convex", "2 0-2 none/convex"],
        rows(parse("  \n  1\n  ")),
      )
    ),
    test_case("Trailing whitespace gives a straight right edge", `Quick, () =>
      check(
        list(string),
        "rows",
        ["0 0-6 convex/none", "1 2-3 convex/convex"],
        rows(parse("1 +   \n  2")),
      )
    ),
    test_case(
      "A trailing linebreak leaves the row above it last",
      `Quick,
      () => {
        check(
          list(string),
          "whitespace-only row",
          ["0 0-1 convex/convex", "1 0-2 none/convex"],
          rows(parse("1\n  \n")),
        );
        check(
          list(string),
          "row ending in whitespace",
          ["0 0-8 convex/convex"],
          rows(parse("1 + 2   \n")),
        );
      },
    ),
    test_case(
      "A leading linebreak leaves the row below it first",
      `Quick,
      () => {
        check(
          list(string),
          "whitespace-only row",
          ["1 0-2 none/none", "2 2-3 convex/convex"],
          rows(parse("\n  \n  1")),
        );
        check(
          list(string),
          "a second whitespace-only row spans its neighbours",
          ["1 0-2 none/none", "2 0-3 none/none", "3 2-3 convex/convex"],
          rows(parse("\n  \n  \n  1")),
        );
      },
    ),
    test_case("Row after a leading linebreak is trimmed", `Quick, () =>
      check(
        list(string),
        "rows",
        ["1 2-7 convex/convex"],
        rows(parse("\n  1 + 2")),
      )
    ),
    test_case(
      "Inline projector uses its measured span",
      `Quick,
      () => {
        let syntax =
          Test_ProblemCollection.editor_of_src("^^fold(1 + 2)").syntax;
        let row_spans =
          Web.Highlight.rows_of_segment(
            ~measured=syntax.measured,
            ~shape_map=syntax.shape_map,
            ~shape_init=Some(Convex),
            syntax.segment,
          )
          |> List.map(~f=((m: Measured.measurement, _)) =>
               (m.origin.row, m.origin.col, m.last.col)
             );
        let projector =
          switch (syntax.segment) {
          | [Projector(p)] => p
          /* Fixture parses a single fold projector, so any other segment shape
             or piece constructor (including any added later) must fail. */
          | _ => fail("expected a single fold projector")
          };
        let m =
          Measured.find_pr_opt(projector, syntax.measured) |> Option.value_exn;
        check(
          list(triple(int, int, int)),
          "projector highlight matches measured span",
          [(m.origin.row, m.origin.col, m.last.col)],
          row_spans,
        );
      },
    ),
  ]
  @ highlight_law
  @ partial_law,
);
