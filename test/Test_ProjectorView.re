open Alcotest;
open Haz3lcore;
open Poly;
module PV = Web.ProjectorView;
module Node_helpers = Virtual_dom_test_helpers.Node_helpers;

/* A projector's view is kept while what it was drawn from is the same
   (ProjectorView.ViewCache). Statics are the same empty map throughout, as
   while they wait for the typing debounce or are off: nothing here is
   redrawn because of them */

let sliders = "let a = ^^slider(42) in\nlet b = ^^slider(64) in\na";

type editor = {
  owner: int,
  sent: ref(list(Action.t)),
  /* the projectors last drawn, as an action counts them */
  listed: ref(list(Id.t)),
};
let editor = (owner: int): editor => {
  owner,
  sent: ref([]),
  listed: ref([]),
};

let draw =
    (~font_metrics=Web.FontMetrics.init, e: editor, seg: Segment.t)
    : Virtual_dom.Vdom.Node.t => {
  let syntax = CachedSyntax.init(~root=Exp, Zipper.unzip(seg));
  let data =
    PV.Model.mk(
      ~owner=e.owner,
      ~syntax,
      ~indicated=None,
      ~statics=Id.Map.empty,
      ~dynamics=Id.Map.empty,
      ~sample_focus=Language.Sample.Focus.init,
      ~editor_active=true,
      ~elaborated=None,
      ~error_ids=[],
      ~warning_ids=[],
    );
  e.listed := syntax.projector_list;
  Virtual_dom.Vdom.Node.div(
    PV.all(
      a => {
        e.sent := [a, ...e.sent^];
        Ui_effect.Ignore;
      },
      Ui_effect.Ignore,
      font_metrics,
      ~core_settings=Language.CoreSettings.on,
      data,
      syntax.projector_list,
    ),
  );
};

let html = node =>
  node |> Node_helpers.unsafe_convert_exn |> Node_helpers.to_string_html;

/* what is drawn with nothing kept */
let afresh = (~font_metrics=?, seg: Segment.t): string => {
  PV.ViewCache.clear();
  let node = html(draw(~font_metrics?, editor(0), seg));
  PV.ViewCache.clear();
  node;
};

/* the [k]th slider changed, by row */
let click = (k: int, node: Virtual_dom.Vdom.Node.t): unit => {
  let sliders =
    Node_helpers.select(
      Node_helpers.unsafe_convert_exn(node),
      ~selector="input",
    );
  Node_helpers.User_actions.input_text(List.nth_exn(sliders, k), ~text="75");
};

/* the projector the last action sent is for */
let target = (e: editor): option(Id.t) =>
  switch (e.sent^) {
  | [Project(SetSyntax(idx, Slider, _)), ..._] => List.nth(e.listed^, idx)
  | _ => None
  };
let projector_id = testable(Fmt.of_to_string(Id.show), Id.equal);

let sliders_of = (seg: Segment.t): list(Id.t) =>
  Segment.ids(seg)
  |> List.filter(
       ~f=
         Id.Map.mem(
           CachedSyntax.init(~root=Exp, Zipper.unzip(seg)).projectors,
         ),
     );

/* each slider, while the one above it or below it goes and comes back */
let index_moves = () => {
  let seg = CorpusUtil.seg_of(sliders);
  let (without_first, without_second) =
    switch (Segment.top_items(seg)) {
    | [first, second, tail] => (second @ tail, first @ tail)
    | _ => fail("not two items and a tail")
    };
  List.iter(
    [
      ("the one above", without_first, 0),
      ("the one below", without_second, 1),
    ],
    ~f=((what, fewer, other)) => {
      PV.ViewCache.clear();
      let e = editor(0);
      let id = List.hd_exn(sliders_of(fewer));
      let clicked = (name, k, seg) => {
        click(k, draw(e, seg));
        check(
          option(projector_id),
          name ++ " " ++ what,
          Some(id),
          target(e),
        );
      };
      clicked("without", 0, fewer);
      clicked("with", 1 - other, seg);
      clicked("again without", 0, fewer);
    },
  );
};

let syntax_changes = () => {
  let seg = CorpusUtil.seg_of("^^slider(42)");
  let other = CorpusUtil.seg_of("^^slider(64)");
  /* the slider's value swapped under its id, as SetSyntax does */
  let changed: Segment.t =
    switch (seg, other) {
    | ([Projector(p)], [Projector(q)]) => [
        Projector({
          ...p,
          syntax: q.syntax,
        }),
      ]
    | _ => fail("not one projector")
    };
  let want = afresh(changed);
  let e = editor(0);
  let before = html(draw(e, seg));
  let after = html(draw(e, changed));
  check(bool, "the two differ", true, before != after);
  check(string, "drawn from the new syntax", want, after);
};

let font_changes = () => {
  let seg =
    switch (CorpusUtil.seg_of("^^fold(1 + 2)")) {
    | [Projector(p)] => [
        Piece.Projector({
          ...p,
          model: "((text fold)(expanded true)(always_render false))",
        }),
      ]
    | _ => fail("not one projector")
    };
  let font_metrics: Web.FontMetrics.t = {
    row_height: 2. *. Web.FontMetrics.init.row_height,
    col_width: 2. *. Web.FontMetrics.init.col_width,
  };
  let want = afresh(~font_metrics, seg);
  let e = editor(0);
  ignore(draw(e, seg));
  let misses = PV.ViewCache.misses^;
  check(
    string,
    "drawn at the new size",
    want,
    html(draw(~font_metrics, e, seg)),
  );
  check(int, "the font changed", misses + 1, PV.ViewCache.misses^);
};

/* Two editors can share even the measurement. Keep both nodes alive and
   click both after drawing the second editor. */
let two_editors = () => {
  PV.ViewCache.clear();
  let seg = CorpusUtil.seg_of(sliders);
  let make = () =>
    Web.CodeWithStatics.Model.mk(
      Editor.Model.mk(~root=Exp, Zipper.unzip(seg)),
    );
  let (first, second) = (make(), make());
  let (a, b) = (editor(first.view_id), editor(second.view_id));
  let left = draw(a, seg);
  let right = draw(b, seg);
  click(0, left);
  check(int, "left", 1, List.length(a.sent^));
  check(int, "right not touched", 0, List.length(b.sent^));
  click(0, right);
  check(int, "right", 1, List.length(b.sent^));
  check(int, "left unchanged", 1, List.length(a.sent^));
};

/* what the cache is for */
let kept = () => {
  PV.ViewCache.clear();
  let seg = CorpusUtil.seg_of(sliders);
  let e = editor(0);
  ignore(draw(e, seg));
  let misses = PV.ViewCache.misses^;
  ignore(draw(e, seg));
  check(int, "nothing redrawn", misses, PV.ViewCache.misses^);
};

let tests = (
  "ProjectorView",
  [
    test_case("a projector that moved up or down", `Quick, index_moves),
    test_case("new syntax under the same id", `Quick, syntax_changes),
    test_case("a new font size", `Quick, font_changes),
    test_case("two editors on one program", `Quick, two_editors),
    test_case("an unchanged projector is kept", `Quick, kept),
  ],
);
