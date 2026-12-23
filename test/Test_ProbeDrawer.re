/* What a probe's model and samples decide about its drawer: which rich
   views open it, how many rows it takes, and what it draws. */
open Alcotest;
module H = Virtual_dom_test_helpers.Node_helpers;
open Haz3lcore;
open Language;

module G = IdTagged.FreshGrammar.Exp;

/* A table with one column and this many rows of data; its header adds one. */
let table = (rows: int): Exp.t =>
  G.list_lit(
    List.init(rows, ~f=n =>
      G.parens(G.tuple([G.tup_label(G.label("x"), G.int(n))]))
    ),
  );

/* The statics of some expression; what matters is that there are some. */
let statics: Statics.Info.t = {
  let term = G.int(1);
  let (map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  Id.Map.find_exn(map, Exp.rep_id(term));
};

let frame = (name: string): CallStack.frame => {
  id: Id.mk_str(name),
  name: Some(name),
  fn_def_id: None,
};

/* A probe that sampled these values, one per call, with the focus on the
   first. */
let probe = (values: list(Exp.t)): ProjectorBase.info => {
  let stack = i => [frame("call" ++ string_of_int(i))];
  {
    id: Id.mk_str("probe"),
    syntax: [],
    statics: Some(statics),
    dynamics:
      Some({
        samples:
          List.mapi(values, ~f=(i, value): Sample.t =>
            {
              id: i,
              syntax_id: Id.invalid,
              value,
              env: Sample.Env.empty,
              call_stack: stack(i),
              args: None,
              frame: None,
              time: 0.0,
              seq: i,
              origin: Probe,
              step_start: i,
              step_end: i,
            }
          ),
        sample_focus: {
          ...Sample.Focus.init,
          call_stack: stack(0),
          index: 0,
        },
        pinned_interval: None,
      }),
    elaborated: None,
    utility: ProjectorInfo.utility,
  };
};

let model_of = (rid: string): ProbeProj.M.model =>
  ProbeProj.model_string_for_renderer(rid)
  |> Option.value_exn
  |> Sexplib.Sexp.of_string
  |> ProbeProj.M.model_of_sexp;

let read = (model: ProbeProj.M.model): ProbeProj.probe_model =>
  model |> ProbeProj.M.sexp_of_model |> ProbeProj.probe_model_of_sexp;

let plain: ProbeProj.M.model =
  ProbeProj.M.init(Exp(G.int(1))) |> Option.value_exn;

let update = (info, action: ProbeProj.action, model): ProbeProj.M.model =>
  ProbeProj.M.update(
    model,
    info,
    ProbeProj.M.action_of_sexp(ProbeProj.sexp_of_action(action)),
  );

/* Choosing `View as <rid>` on the value. */
let view_as = (rid: string, value: Exp.t): ProbeProj.action => {
  let r = RichProbeRegistry.find(rid) |> Option.value_exn;
  ToggleRenderer(r.init_model(Sort.Exp, value));
};

let drawer_rows = (info, model): int =>
  switch (ProbeProj.M.placeholder(model, info).vertical) {
  | Tab(n) => n
  | Inline
  | Block(_) => 0
  };

let in_window = (window: Sample.Window.mode, f: unit => 'a): 'a => {
  let before = ProbeProj.Settings.s^;
  ProbeProj.Settings.s :=
    {
      ...before,
      window,
    };
  Exn.protect(~f, ~finally=() => ProbeProj.Settings.s := before);
};

/* What the probe draws, inline and in its drawer. Embedded code is left out. */
let view = (~local=_ => Ui_effect.Ignore, info, model): ProjectorBase.View.t =>
  ProbeProj.M.view({
    model,
    info,
    local,
    parent: _ => Ui_effect.Ignore,
    view_seg:
      (~background as _=?, ~classes as _=?, ~text_only as _=?, _, _) => Virtual_dom.Vdom.Node.none,
    status: {
      kind: Probe,
      sort: Exp,
      indication: None,
      selected: false,
      error: false,
      warning: false,
    },
    core_settings: CoreSettings.on,
  });

let drawer = (info, model): H.t =>
  switch (view(info, model).below) {
  | Some(node) => H.unsafe_convert_exn(node)
  | None => fail("expected an open drawer")
  };

/* How many times Shift+Right on the open drawer resizes its samples. */
let resizes = (info, model): int => {
  let calls = ref(0);
  let local = action => {
    switch (ProbeProj.action_of_sexp(ProbeProj.M.sexp_of_action(action))) {
    | SetDrawerWidth(_) => incr(calls)
    | _ => () /* this counts one action, whatever others there are */
    };
    Ui_effect.Ignore;
  };
  let js = Js_of_ocaml.Js.Unsafe.inject;
  let bool = b => js(Js_of_ocaml.Js.bool(b));
  let ignore = js(Js_of_ocaml.Js.wrap_callback(() => ()));
  view(~local, info, model).below
  |> Option.value_exn
  |> H.unsafe_convert_exn
  |> H.select_first_exn(~selector=".live-offside")
  |> H.trigger(
       ~event_name="onkeydown",
       ~extra_fields=[
         ("key", js(Js_of_ocaml.Js.string("ArrowRight"))),
         ("code", js(Js_of_ocaml.Js.string(""))),
         ("shiftKey", bool(true)),
         ("ctrlKey", bool(false)),
         ("altKey", bool(false)),
         ("metaKey", bool(false)),
         ("preventDefault", ignore),
         ("stopPropagation", ignore),
       ],
     );
  calls^;
};

let count = (node: H.t, selector: string): int =>
  List.length(H.select(node, ~selector));

let attribute = (node: H.t, name: string): option(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.Assoc.find(attributes, ~equal=String.equal, name)
  | Text(_)
  | Widget => None
  };

/* The table with the menu of its first column open. */
let with_column_menu = (model: ProbeProj.M.model): ProbeProj.M.model => {
  let r = RichProbeRegistry.find("table") |> Option.value_exn;
  update(
    probe([]),
    RendererAction(
      ShowMenu(0) |> TableRenderer.sexp_of_action |> r.action_payload_of_sexp,
    ),
    model,
  );
};

/* The classes on the page's body while [f] runs, with a way to press and
   release keys, or to give a text field the focus. */
type keyboard = {
  down: string => unit,
  up: string => unit,
  blur: unit => unit,
  type_in_field: bool => unit,
  resize_cursor: unit => bool,
};

let with_keyboard = (f: keyboard => unit): unit => {
  module Js = Js_of_ocaml.Js;
  let handlers: ref(list((string, Js.Unsafe.any))) = ref([]);
  let listen = [
    (
      "addEventListener",
      Js.Unsafe.inject(
        Js.wrap_callback((name, handler) =>
          handlers := [(Js.to_string(name), handler), ...handlers^]
        ),
      ),
    ),
  ];
  let fire = (name, key) => {
    let event =
      Js.Unsafe.obj([|("key", Js.Unsafe.inject(Js.string(key)))|]);
    let handler = List.Assoc.find_exn(handlers^, ~equal=String.equal, name);
    ignore(Js.Unsafe.fun_call(handler, [|event|]));
  };
  let body =
    Js.Unsafe.eval_string(
      {|(() => { const set = new Set(); return {classList: {
           add: c => set.add(c), remove: c => set.delete(c), contains: c => set.has(c)}} })()|},
    );
  let field = Js.Unsafe.eval_string({|({closest: () => ({})})|});
  let focus = el => Js.Unsafe.set(FakePage.document(), "activeElement", el);
  FakePage.with_props(
    FakePage.document(),
    [
      ("body", body),
      ("activeElement", Js.Unsafe.inject(Js.null)),
      ...listen,
    ],
    () =>
    FakePage.with_props(
      FakePage.window,
      listen,
      () => {
        ProbeProj.ResizeCursor.install();
        f({
          down: fire("keydown"),
          up: fire("keyup"),
          blur: () => fire("blur", ""),
          type_in_field: on => focus(on ? field : Js.Unsafe.inject(Js.null)),
          resize_cursor: () =>
            Js.to_bool(
              Js.Unsafe.meth_call(
                Js.Unsafe.get(body, "classList"),
                "contains",
                [|Js.Unsafe.inject(Js.string("shift-held"))|],
              ),
            ),
        });
      },
    )
  );
};

let tests = (
  "ProbeDrawer",
  [
    test_case(
      "viewing even a short table opens the drawer, and again hides it",
      `Quick,
      () => {
        let info = probe([table(1)]);
        let shown = plain |> update(info, view_as("table", table(1)));
        check(bool, "drawer opened", true, read(shown).drawer_mode);
        check(int, "header and one row", 2, drawer_rows(info, shown));
        let hidden = shown |> update(info, view_as("table", table(1)));
        check(
          bool,
          "table gone",
          true,
          Option.is_none(read(hidden).active_renderer),
        );
      },
    ),
    test_case(
      "in Many mode the drawer is as tall as the tallest sample's table",
      `Quick,
      () => {
        let info = probe([table(1), table(5), table(3)]);
        let model = model_of("table");
        let rows = window =>
          in_window(window, () => drawer_rows(info, model));
        check(int, "Single: the focused sample's", 2, rows(Single));
        check(int, "Many: the tallest", 6, rows(Many));
      },
    ),
    test_case(
      "Shift+Right resizes a drawer's samples, but not a table",
      `Quick,
      () => {
        let info = probe([table(3)]);
        check(int, "samples", 1, resizes(info, model_of("drawer")));
        check(int, "table", 0, resizes(info, model_of("table")));
      },
    ),
    test_case(
      "a drawer never takes more rows than its cap, default or dragged",
      `Quick,
      () => {
        let info = probe([table(40)]);
        let model = model_of("table");
        check(
          int,
          "default cap",
          ProbeProj.DrawerHeight.cap(read(model)),
          drawer_rows(info, model),
        );
        let dragged = model |> update(info, SetDrawerRows(25, None));
        check(int, "dragged taller", 25, drawer_rows(info, dragged));
        let shrunk = model |> update(info, SetDrawerRows(8, None));
        check(int, "dragged shorter", 8, drawer_rows(info, shrunk));
      },
    ),
    test_case(
      "the table's trigger opens the drawer; the card's doesn't",
      `Quick,
      () => {
        check(bool, "table", true, read(model_of("table")).drawer_mode);
        check(bool, "card", false, read(model_of("card")).drawer_mode);
      },
    ),
    test_case(
      "the chevron opens a drawer, and closing it drops its table",
      `Quick,
      () => {
        let info = probe([table(2)]);
        let opened = plain |> update(info, ToggleDrawerMode);
        check(bool, "opened", true, read(opened).drawer_mode);
        let closed =
          model_of("table") |> update(info, ToggleDrawerMode) |> read;
        check(bool, "closed", false, closed.drawer_mode);
        check(
          bool,
          "table dropped",
          true,
          Option.is_none(closed.active_renderer),
        );
      },
    ),
    test_case(
      "pinning the enclosing call pins the call the sample came from",
      `Quick,
      () => {
        let samples =
          (probe([table(1)]).dynamics |> Option.value_exn).samples;
        let sample = List.hd_exn(samples);
        let pin = (call_stack): option(CallStack.t) =>
          switch (
            ProbeProj.enclosing_call_pin({
              ...sample,
              call_stack,
            })
          ) {
          | Some(TogglePin(stack)) => Some(stack)
          | Some(_)
          | None => None
          };
        let inner = [frame("inner"), frame("outer")];
        check(
          bool,
          "whole stack",
          true,
          Option.equal(CallStack.equal, Some(inner), pin(inner)),
        );
        check(
          bool,
          "no call, no pin",
          true,
          Option.is_none(
            ProbeProj.enclosing_call_pin({
              ...sample,
              call_stack: [],
            }),
          ),
        );
      },
    ),
    test_case(
      "Many mode draws every sample's table, and only one is live",
      `Quick,
      () => {
        let info = probe([table(1), table(5), table(3)]);
        let model = model_of("table") |> with_column_menu;
        let many = in_window(Many, () => drawer(info, model));
        check(int, "tables", 3, count(many, "table"));
        check(int, "live", 1, count(many, ".rich-sample.live"));
        check(int, "one open menu", 1, count(many, ".column-menu"));
        check(
          int,
          "in the live table",
          1,
          count(many, ".rich-sample.live .column-menu"),
        );
        /* what SampleAnchor scrolls to when the focus moves to a sample */
        check(
          list(string),
          "each table names its sample",
          ["0", "1", "2"],
          H.select(many, ~selector=".rich-sample")
          |> List.filter_map(~f=attribute(_, "data-sample-id")),
        );
        check(
          int,
          "the live one is the indicated sample's",
          1,
          count(many, ".rich-sample.live.indicated-sample"),
        );
        let single = in_window(Single, () => drawer(info, model));
        check(int, "Single: one table", 1, count(single, "table"));
      },
    ),
    test_case(
      "tables on the page don't share column menu ids",
      `Quick,
      () => {
        let button_ids = (info): list(string) =>
          in_window(Many, () => drawer(info, model_of("table")))
          |> H.select(~selector=".closure-nav-button")
          |> List.filter_map(~f=attribute(_, "id"));
        let info = probe([table(1), table(2)]);
        let ids =
          button_ids(info)
          @ button_ids({
              ...info,
              id: Id.mk_str("another probe"),
            });
        check(int, "four buttons", 4, List.length(ids));
        check(
          bool,
          "all different",
          false,
          List.contains_dup(ids, ~compare=String.compare),
        );
      },
    ),
    test_case(
      "a column menu floats above the boxes that clip its table",
      `Quick,
      () => {
        let menu =
          drawer(probe([table(2)]), model_of("table") |> with_column_menu)
          |> H.select_first_exn(~selector=".menu-open .column-menu");
        check(
          bool,
          "floating",
          true,
          H.has_class(~cls="floating-fixed", menu),
        );
        check(
          option(string),
          "hangs from its header cell",
          Some("menu-open"),
          attribute(menu, "data-float-anchor-class"),
        );
      },
    ),
    test_case(
      "a sample's menu floats, and flips where it has no room",
      `Quick,
      () => {
        let info = probe([G.int(1)]);
        let menu_of = (node: option(Virtual_dom.Vdom.Node.t)) =>
          node
          |> Option.value_exn
          |> H.unsafe_convert_exn
          |> H.select_first(~selector=".sample-context-menu");
        check(
          bool,
          "closed",
          true,
          Option.is_none(menu_of(view(info, plain).offside)),
        );
        ProbeProj.Settings.set_open_dropdown(Some("sample-dropdown-0"));
        let (inline, in_drawer) =
          Exn.protect(
            ~f=
              () =>
                (
                  menu_of(view(info, plain).offside),
                  menu_of(
                    view(info, plain |> update(info, ToggleDrawerMode)).
                      below,
                  ),
                ),
            ~finally=() => ProbeProj.Settings.set_open_dropdown(None),
          );
        List.iter(
          [("inline", inline), ("in the drawer", in_drawer)],
          ~f=((where, menu)) => {
            let menu = Option.value_exn(menu);
            check(
              bool,
              where ++ ": floats",
              true,
              H.has_class(~cls="floating-fixed", menu),
            );
            check(
              option(string),
              where ++ ": flips",
              Some("true"),
              attribute(menu, "data-float-flip"),
            );
          },
        );
      },
    ),
    test_case(
      "samples show a resize cursor while Shift alone is held", `Quick, () =>
      with_keyboard(({ down, up, blur, type_in_field, resize_cursor }) => {
        let shows = (msg, expected) =>
          check(bool, msg, expected, resize_cursor());
        down("Shift");
        shows("Shift held", true);
        up("Shift");
        shows("released", false);
        down("Shift");
        down("A");
        shows("a capital letter", false);
        down("Shift");
        blur();
        shows("the window lost focus", false);
        type_in_field(true);
        down("Shift");
        shows("typing in a text field", false);
      })
    ),
  ],
);
