open Alcotest;
open Haz3lcore;
open Poly;
module PV = Web.ProjectorView;
module Node_helpers = Virtual_dom_test_helpers.Node_helpers;

/* A projector's view is kept while what it was drawn from is the same
   (ProjectorView.ViewCache). Statics are the same empty map throughout, as
   while they wait for the typing debounce or are off: nothing here is
   redrawn because of them */

let boxes = "let a = ^^check(true) in\nlet b = ^^check(false) in\na";

type editor = {
  cache: Measured.Incr.cache,
  sent: ref(list(Action.t)),
  /* the projectors last drawn, as an action counts them */
  listed: ref(list(Id.t)),
};
let editor = (): editor => {
  cache: Measured.Incr.mk_cache(),
  sent: ref([]),
  listed: ref([]),
};

let draw =
    (~font_metrics=Web.FontMetrics.init, e: editor, seg: Segment.t)
    : Virtual_dom.Vdom.Node.t => {
  let syntax =
    CachedSyntax.init(~root=Exp, ~m_cache=e.cache, Zipper.unzip(seg));
  let data =
    PV.Model.mk(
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

let html = Test_ChunkViews.serialize(~inner=false);

/* what is drawn with nothing kept */
let afresh = (~font_metrics=?, seg: Segment.t): string => {
  Hashtbl.clear(PV.ViewCache.cache);
  let node = html(draw(~font_metrics?, editor(), seg));
  Hashtbl.clear(PV.ViewCache.cache);
  node;
};

/* the [k]th box clicked, by row */
let click = (k: int, node: Virtual_dom.Vdom.Node.t): unit => {
  let boxes =
    Node_helpers.select(
      Node_helpers.unsafe_convert_exn(node),
      ~selector="input",
    );
  Node_helpers.User_actions.input_text(List.nth_exn(boxes, k), ~text="");
};

/* the projector the last action sent is for */
let target = (e: editor): option(Id.t) =>
  switch (e.sent^) {
  | [Project(SetSyntax(idx, Checkbox, _)), ..._] =>
    List.nth(e.listed^, idx)
  | _ => None
  };
let projector_id = testable(Fmt.of_to_string(Id.show), Id.equal);

let boxes_of = (seg: Segment.t): list(Id.t) =>
  Segment.ids(seg)
  |> List.filter(
       ~f=
         Id.Map.mem(
           CachedSyntax.init(~root=Exp, Zipper.unzip(seg)).projectors,
         ),
     );

/* each box, while the one above it or below it goes and comes back */
let index_moves = () => {
  let seg = CorpusUtil.seg_of(boxes);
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
      Hashtbl.clear(PV.ViewCache.cache);
      let e = editor();
      let id = List.hd_exn(boxes_of(fewer));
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
  let seg = CorpusUtil.seg_of("^^check(true)");
  let other = CorpusUtil.seg_of("^^check(false)");
  /* the box's value swapped under its id, as SetSyntax does */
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
  let e = editor();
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
  let e = editor();
  ignore(draw(e, seg));
  check(
    string,
    "drawn at the new size",
    want,
    html(draw(~font_metrics, e, seg)),
  );
};

/* editors that share a projector's id (a stack cell and its program) */
let two_editors = () => {
  Hashtbl.clear(PV.ViewCache.cache);
  let seg = CorpusUtil.seg_of(boxes);
  let (a, b) = (editor(), editor());
  ignore(draw(a, seg));
  click(0, draw(b, seg));
  check(int, "the first editor is left alone", 0, List.length(a.sent^));
  check(int, "the second takes the click", 1, List.length(b.sent^));
};

/* what the cache is for */
let kept = () => {
  Hashtbl.clear(PV.ViewCache.cache);
  let seg = CorpusUtil.seg_of(boxes);
  let e = editor();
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
