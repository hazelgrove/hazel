open Alcotest;
open Haz3lcore;
module H = Virtual_dom_test_helpers.Node_helpers;
module PV = Web.ProjectorView;
module Cache = PV.ViewCache;
module D = Test_ProbeDrawer;
let globals = Test_HighlightProjector.globals;
let html = n => H.to_string_html(H.unsafe_convert_exn(n));

let data = (~indicated=None, ~elaborated=None, syntax) =>
  PV.Model.mk(
    ~syntax,
    ~indicated,
    ~statics=Id.Map.empty,
    ~dynamics=Id.Map.empty,
    ~sample_focus=Language.Sample.Focus.init,
    ~editor_active=true,
    ~elaborated,
    ~error_ids=[],
    ~warning_ids=[],
  );

let frame =
    (~globals=globals, ~inject=_ => Ui_effect.Ignore, ~indicated=None, z) => {
  let s = CachedSyntax.init(z);
  Cache.new_frame();
  PV.all(
    inject,
    Ui_effect.Ignore,
    ~globals,
    data(~indicated, s),
    s.projector_list,
  )
  |> Virtual_dom.Vdom.Node.div;
};

/* Exercise both kinds of callbacks on a retained view. The slider changes
   the syntax. Double-clicking an indicated fold changes its local model. */
let interact = (p: Base.projector, z, n) => {
  let sent = ref([]);
  let inject = a => {
    sent := [a, ...sent^];
    Ui_effect.Ignore;
  };
  let view = indicated =>
    frame(~inject, ~indicated, z) |> H.unsafe_convert_exn;
  switch (p.kind) {
  | Slider =>
    let inputs = H.select(view(None), ~selector="input");
    H.User_actions.input_text(List.nth_exn(inputs, n), ~text="75");
  | Fold =>
    let target =
      Indicated.{
        piece: Projector(p),
        side: Left,
        relation: Sibling,
      };
    let toggle =
      H.select_first_exn(view(Some(target)), ~selector=".indicated div");
    H.trigger(toggle, ~event_name="ondblclick");
  /* These are the only two controls with gestures in this fixture. */
  | _ => fail("expected a slider or a fold")
  };
  /* Each gesture sends exactly one action of its own kind. An extra
     callback could update a neighbour as well as the intended control. */
  switch (p.kind, sent^) {
  | (Slider, [Project(SetSyntax(i, Slider, _))])
  | (Fold, [Project(SetModel(i, Fold, _))]) => i
  | _ => fail("expected one slider edit or one local fold toggle")
  };
};

/* The action still targets the same projector after a neighbour appears
   or disappears. The action index need not be the visual position. */
let moved = source => {
  let both = AtOnce.zipper(source);
  let click = (p: Base.projector, z, n) => {
    let i = interact(p, z, n);
    let ids = CachedSyntax.init(z).projector_list;
    check(
      option(testable(Fmt.of_to_string(Id.show), Id.equal)),
      "action target in " ++ source,
      Some(p.id),
      List.nth(ids, i),
    );
  };
  switch (Zipper.zip(both)) {
  | [Projector(a), _, Projector(b)] =>
    List.iteri(
      [a, b],
      ~f=(i, p) => {
        let one = Zipper.unzip([Projector(p)]);
        click(p, one, 0);
        click(p, both, i);
        check(int, "reused beside a neighbour", 1, Cache.hits^);
        click(p, one, 0);
        check(int, "reused alone", 1, Cache.hits^);
      },
    )
  | _ => fail("expected two projectors in " ++ source)
  };
};

/* Changing just one input must both change the view and give the
   exact same result as drawing the new state with nothing retained. */
let changes = (name, before, after) => {
  Cache.clear();
  let old = before();
  let warm = after();
  Cache.clear();
  let cold = after();
  check(bool, name ++ " changes the display", false, Poly.equal(old, cold));
  check(
    bool,
    name ++ " agrees with a fresh drawing",
    true,
    Poly.equal(warm, cold),
  );
};

let syntax_changes = () => {
  let z = AtOnce.zipper("^^slider(42)");
  let changed =
    Test_CompletionBoundaries.press(
      ~root=Exp,
      z,
      Project(SetSyntax(0, Slider, Zipper.zip(AtOnce.zipper("64")))),
    );
  let ids = z => CachedSyntax.init(z).projector_list;
  check(int, "one slider", 1, List.length(ids(z)));
  check(bool, "same id", true, List.equal(Id.equal, ids(z), ids(changed)));
  changes("slider", () => html(frame(z)), () => html(frame(changed)));
};

/* SetFontMetrics belongs to the page. Exercise its invalidation, too. */
let font_changes = () => {
  let z = AtOnce.zipper("^^fold(1 + 2)");
  let page = Test_Undo.mk_model();
  let old = page.current.globals.live.font_metrics;
  let large =
    Web.FontMetrics.{
      row_height: 2. *. old.row_height,
      col_width: 2. *. old.col_width,
    };
  ignore(frame(~globals=page.current.globals, z));
  let resized = Test_Undo.apply(page, Globals(SetFontMetrics(large)));
  let draw = () => html(frame(~globals=resized.current.globals, z));
  let warm = draw();
  check(int, "drawn at the new size", 1, Cache.misses^);
  Cache.clear();
  check(string, "font", draw(), warm);
};

/* Compare the cacheable view, including its menus and drawers, before
   the wrapper supplies position and classes on every draw. */
let render = (d: PV.Model.projector_data) => {
  Cache.new_frame();
  let v =
    PV.mk_view(
      _ => Ui_effect.Ignore,
      Ui_effect.Ignore,
      ~globals,
      d,
      [d.p.id],
    );
  (
    v.error,
    List.map(
      [Some(v.inline), v.overlay, v.offside, v.below],
      ~f=Option.map(~f=html),
    ),
  );
};

let table_changes = n => {
  let syntax = CachedSyntax.init(AtOnce.zipper("^^table([(x = 1, y = 2)])"));
  let table = elaborated => List.hd_exn(data(~elaborated, syntax));
  let written = table(None);
  let body = written.info.syntax;
  let row = D.table(1 + n mod 3);
  let value = {
    ...row,
    annotation: {
      ...row.annotation,
      ids: [Segment.root_id(Segment.skel(body), body)],
    },
  };
  changes(
    "elaboration",
    () => render(written),
    () => render(table(Some(value))),
  );
};

let probe_view = (run: Language.Dynamics.Info.t) => {
  let syntax = CachedSyntax.init(AtOnce.zipper("1"));
  let id = List.hd_exn(Segment.ids(syntax.segment));
  let statics = Id.Map.singleton(id, D.statics);
  let dynamics = Id.Map.singleton(id, run.samples);
  let initial = D.read(D.plain);
  let view =
      (
        ~statics=statics,
        ~dynamics=dynamics,
        ~sample_focus=run.sample_focus,
        ~editor_active=true,
        ~drawer_mode=false,
        (),
      ) => {
    let model =
      ProbeProj.sexp_of_probe_model({
        ...initial,
        drawer_mode,
      })
      |> Sexplib.Sexp.to_string;
    let entry: Refractors.entry = {
      kind: Probe,
      model,
    };
    Web.RefractorView.mk_data(
      ~refractors=Id.Map.singleton(id, entry),
      ~syntax,
      ~indicated=None,
      ~statics,
      ~dynamics,
      ~sample_focus,
      ~editor_active,
      (),
    )
    |> List.hd_exn
    |> render;
  };
  (ProbeProj.sample_menu(id, List.hd_exn(run.samples)), view);
};

let probe_changes = n => {
  module S = ProbeProj.Settings;
  let values = [D.G.int(n), D.G.int(n + 10)];
  let run = focus => Option.value_exn(D.probe(~focus, values).dynamics);
  let (menu, draw) = probe_view(run(0));
  let ready = () => draw();
  let old = S.s^;
  Exn.protect(
    ~finally=
      () => {
        S.s := old;
        incr(S.version);
      },
    ~f=
      () => {
        S.go(SetWindow(Many));
        changes("statics", () => draw(~statics=Id.Map.empty, ()), ready);
        changes("dynamics", () => draw(~dynamics=Id.Map.empty, ()), ready);
        changes("sample focus", ready, () =>
          draw(~sample_focus=run(1).sample_focus, ())
        );
        changes("model", ready, () => draw(~drawer_mode=true, ()));
        changes("menu", ready, () => D.with_menu(menu, ready));
        D.with_menu(menu, () =>
          changes("active editor", ready, () =>
            draw(~editor_active=false, ())
          )
        );
        changes(
          "window",
          ready,
          () => {
            S.go(SetWindow(Single));
            draw();
          },
        );
      },
  );
};

let isolated = f => {
  Cache.clear();
  Exn.protect(~finally=Cache.clear, ~f);
};

let tests = (
  "ProjectorView",
  [
    test_case("a projector that moved up or down", `Quick, () =>
      isolated(() => moved("^^slider(42);^^slider(64)"))
    ),
    test_case("a moved fold toggles its own model", `Quick, () =>
      isolated(() => moved("^^fold(1);^^fold(2)"))
    ),
    test_case("new syntax under the same id", `Quick, () =>
      isolated(syntax_changes)
    ),
    test_case("a new font size", `Quick, () => isolated(font_changes)),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=18,
      "projector changes agree with an empty view cache",
      QCheck.int_bound(999),
      n =>
      isolated(() => {
        table_changes(n);
        probe_changes(n);
        true;
      })
    ),
);
