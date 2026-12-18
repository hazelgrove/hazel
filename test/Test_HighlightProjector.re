open Alcotest;
open Haz3lcore;
open Language;
open Web;

/* Highlight.color on terms under a projector. The explainer asks for the
   terms of a livelit (its name, its model) when the caret is on it; they
   have no layout of their own, and asking a tile with no layout for its
   shards used to fail the whole view (find_shards: sel_of_tile). */

let src =
  "let ^dbl = " ++ Test_UserLivelits.dbl_def ++ " in ^^livelit(^dbl(21))";

let nested_src =
  "let ^dbl = "
  ++ Test_UserLivelits.dbl_def
  ++ " in ((^^livelit(^dbl(5)) + 1) + 2)";

let syntax_of = (src: string): (Segment.t, CachedSyntax.t) => {
  let seg =
    switch (CorpusUtil.parse(src)) {
    | Some(seg) => seg
    | None => fail("parse")
    };
  let z = Zipper.unzip(seg);
  let (info_map, _) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      MakeTerm.go(seg).term,
    );
  (seg, CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, z));
};

/* every term of the program, colored; raises if any coloring does */
let color_all = (src: string) => {
  let (_, syntax) = syntax_of(src);
  let color = id =>
    Highlight.color(
      ~syntax,
      ~font_metrics=FontMetrics.init,
      ["explainer"],
      id,
    );
  List.map(color, List.map(fst, Id.Map.bindings(syntax.term_data)));
};

let colors_some_not_all = (src: string, ()) => {
  let results = color_all(src);
  /* the program is not vacuous: some terms color, and some (those
     under the projector) do not */
  check(bool, "some term colors", true, List.exists(r => r != [], results));
  check(bool, "some term does not", true, List.mem([], results));
};

/* a hole no layout has seen */
let stray_grout = (): Piece.t =>
  Grout(
    Grout.{
      id: Id.mk(),
      shape: Convex,
    },
  );

let tests = (
  "Highlight.color",
  [
    test_case(
      "every term of a livelit program colors without raising",
      `Quick,
      colors_some_not_all(src),
    ),
    test_case(
      "and so with the livelit nested in parentheses (2810/F3)",
      `Quick,
      colors_some_not_all(nested_src),
    ),
    test_case(
      "a laid-out program is laid out throughout",
      `Quick,
      () => {
        let (seg, syntax) = syntax_of(nested_src);
        check(
          bool,
          "the whole program",
          true,
          Highlight.laid_out(~measured=CachedSyntax.measured(syntax), seg),
        );
      },
    ),
    test_case(
      "a segment with no tile is still asked",
      `Quick,
      () => {
        /* a term that is only a hole has no tile; a guard that asks tiles
           alone passes it, and coloring it then fails on the grout */
        let (_, syntax) = syntax_of(src);
        check(
          bool,
          "a lone unmeasured hole",
          false,
          Highlight.laid_out(
            ~measured=CachedSyntax.measured(syntax),
            [stray_grout()],
          ),
        );
      },
    ),
    test_case(
      "a piece nested in a laid-out tile is asked too",
      `Quick,
      () => {
        /* the outermost tile has a layout; a piece put in its first child
           has none, and the walk into children must find that */
        let (seg, syntax) = syntax_of(nested_src);
        let measured = CachedSyntax.measured(syntax);
        let with_stray =
          List.map(
            (p: Piece.t) =>
              switch (p) {
              | Tile({children: [c, ...cs], _} as t) =>
                Piece.Tile({
                  ...t,
                  children: [[stray_grout(), ...c], ...cs],
                })
              | p => p
              },
            seg,
          );
        check(
          bool,
          "some tile has a child",
          true,
          List.exists(
            (p: Piece.t) =>
              switch (p) {
              | Tile({children: [_, ..._], _}) => true
              | _ => false
              },
            seg,
          ),
        );
        check(
          bool,
          "unmeasured below a measured tile",
          false,
          Highlight.laid_out(~measured, with_stray),
        );
      },
    ),
  ],
);
