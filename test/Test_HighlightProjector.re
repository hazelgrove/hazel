open Alcotest;
open Haz3lcore;
open Language;

/* The explainer's highlighting with the caret on a term. A projector draws in
   the place of its syntax, so the terms inside it have no place on screen,
   while the explainer may still ask to color them. */

let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());

/* The first projector drawn in a segment */
let rec shown_projector = (segment: Segment.t): option(Id.t) =>
  List.find_map(segment, ~f=(p: Piece.t) =>
    switch (p) {
    | Projector(pr) => Some(pr.id)
    | Tile(t) => List.find_map(t.children, ~f=shown_projector)
    | Grout(_)
    | Secondary(_) => None
    }
  );

/* The first tile of a segment that is written with `token` */
let rec tile = (token: string, segment: Segment.t): option(Id.t) =>
  List.find_map(segment, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) when String.equal(Tile.token(t, 0), token) => Some(t.id)
    | Tile(t) => List.find_map(t.children, ~f=child => tile(token, child))
    | Projector(_)
    | Grout(_)
    | Secondary(_) => None
    }
  );

let colors = (~caret_on, source) => {
  let z =
    PersistentZipper.parse_text(~source="highlight test", ~root=Exp, source)
    |> Option.value_exn;
  let statics =
    CachedStatics.init(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fun.id,
      ~root=Exp,
      z,
    );
  let syntax =
    CachedSyntax.mk(
      ~info_map=statics.info_map,
      ~dyn_map=Dynamics.Map.empty,
      ~show_implicit_quantifiers=false,
      z,
    );
  let id = Option.value_exn(caret_on(syntax.segment));
  let z = Option.value_exn(Move.jump_to_side_of_id(Left, z, id));
  let decision =
    Web.ExplainThis.decide(
      ~docs=Web.ExplainThisModel.init,
      ~indicated=Indicated.index(z),
      Indicated.ci_of(z, statics.info_map),
    );
  (syntax, statics, fst(Web.ExplainThis.color_map_of(~globals, decision)));
};

/* Each term the explainer asks to color, printed, and whether it got any
   color */
let explain = (~caret_on=shown_projector, source: string) => {
  let (syntax, statics, colors) = colors(~caret_on, source);
  colors
  |> Id.Map.keys
  |> List.map(~f=id =>
       (
         Test_ExplainThis.canonical_id(statics.info_map, id),
         !
           List.is_empty(
             Web.Highlight.color(
               ~syntax,
               ~font_metrics=Web.FontMetrics.init,
               ["highlight"],
               id,
             ),
           ),
       )
     )
  |> List.sort(~compare=Poly.compare);
};

let case = (name, ~caret_on=?, source, expected) =>
  test_case(name, `Quick, () =>
    check(
      list(pair(string, bool)),
      source,
      expected,
      explain(~caret_on?, source),
    )
  );

let hidden = List.map(~f=term => (term, false));
let shown = List.map(~f=term => (term, true));

/* A table gets a single overlay whether the explanation names the table
   or a term enclosing it. Text beside it keeps its own backing. */
let table_color = (~enclosed) => {
  let table = "^^table([(a=1, b=2), (a=3, b=4)])";
  let body = enclosed ? "(" ++ table ++ ")" : table;
  let (syntax, _, map) =
    colors(~caret_on=tile("let"), "let t = " ++ body ++ " in t");
  let id =
    Option.value_exn(
      enclosed ? tile("(", syntax.segment) : shown_projector(syntax.segment),
    );
  let clss = "highlight-code-" ++ Id.Map.find_exn(map, id);
  let nodes =
    Web.Highlight.color(
      ~syntax,
      ~font_metrics=Web.FontMetrics.init,
      [clss],
      id,
    );
  module H = Virtual_dom_test_helpers.Node_helpers;
  let view = Virtual_dom.Vdom.Node.div(nodes) |> H.unsafe_convert_exn;
  check(
    int,
    "one whole table",
    1,
    List.length(H.select(view, ~selector=".projector-highlight." ++ clss)),
  );
  check(
    bool,
    "surrounding text has its own backing",
    enclosed,
    List.length(nodes) > 1,
  );
};

let tests = (
  "HighlightProjector",
  [
    test_case("a table", `Quick, () => table_color(~enclosed=false)),
    test_case("a table inside parentheses", `Quick, () =>
      table_color(~enclosed=true)
    ),
    case("fold", "let x = ^^fold(1 + 2) in x", hidden(["1", "2"])),
    case(
      "nested fold",
      "let x = ^^fold(^^fold(1 + 2) + 3) in x",
      hidden(["3", "^^fold(1 + 2)"]),
    ),
    case("fold over holes", "^^fold(? + ?)", hidden(["?", "?"])),
    case(
      "pattern under a fold",
      "^^fold(fun (a, b) -> a)",
      hidden(["a", "a", "b"]),
    ),
    case(
      "type under a fold",
      "^^fold(type T = Int in 1)",
      hidden(["Int", "T"]),
    ),
    case("livelit", "^^livelit(^slider(50))", hidden(["50", "^slider"])),
    case("probe under a fold", "^^fold(^^probe(1) + 2)", hidden(["1", "2"])),
    /* A probe leaves its syntax on screen */
    case("probe", ~caret_on=tile("+"), "^^probe(1 + 2)", shown(["1", "2"])),
    /* A fold is colored like any other term */
    case(
      "fold seen from outside",
      ~caret_on=tile("let"),
      "let x = ^^fold(1 + 2) in x",
      shown(["^^fold(1 + 2)", "x", "x"]),
    ),
  ],
);
