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

let tests = (
  "Highlight.color",
  [
    test_case(
      "every term of a livelit program colors without raising",
      `Quick,
      () => {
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
        let syntax = CachedSyntax.mk(~info_map, ~dyn_map=Id.Map.empty, z);
        let color = id =>
          Highlight.color(
            ~syntax,
            ~font_metrics=FontMetrics.init,
            ["explainer"],
            id,
          );
        let ids = List.map(fst, Id.Map.bindings(syntax.term_data));
        let results = List.map(color, ids);
        /* the program is not vacuous: some terms color, and some (those
           under the projector) do not */
        check(
          bool,
          "some term colors",
          true,
          List.exists(r => r != [], results),
        );
        check(bool, "some term does not", true, List.mem([], results));
      },
    ),
  ],
);
