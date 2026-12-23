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

/* A probe that sampled these values, one per call, with the focus on one. */
let probe = (~focus=0, values: list(Exp.t)): ProjectorBase.info => {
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
          call_stack: stack(focus),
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

/* What the probe draws, inline and in its drawer. Embedded code is its text. */
let view =
    (~local=_ => Ui_effect.Ignore, ~parent=_ => Ui_effect.Ignore, info, model)
    : ProjectorBase.View.t =>
  ProbeProj.M.view({
    model,
    info,
    local,
    parent,
    view_seg:
      (~background as _=?, ~classes as _=?, ~text_only as _=?, _, seg) =>
      Virtual_dom.Vdom.Node.text(Printer.of_segment(~holes="?", seg)),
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

let drawer = (~parent=?, info, model): H.t =>
  switch (view(~parent?, info, model).below) {
  | Some(node) => H.unsafe_convert_exn(node)
  | None => fail("expected an open drawer")
  };

let js = Js_of_ocaml.Js.Unsafe.inject;

/* An event's fields for the modifier keys, none held. */
let no_modifiers =
  List.map(["shiftKey", "ctrlKey", "altKey", "metaKey"], ~f=key =>
    (key, js(Js_of_ocaml.Js._false))
  );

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
         ("preventDefault", ignore),
         ("stopPropagation", ignore),
         ...List.Assoc.add(
              no_modifiers,
              ~equal=String.equal,
              "shiftKey",
              js(Js_of_ocaml.Js._true),
            ),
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

/* The ids of the samples in a Many mode drawer, from left to right. */
let sample_ids = (drawer: H.t, selector: string): list(string) =>
  H.select(drawer, ~selector)
  |> List.filter_map(~f=attribute(_, "data-sample-id"));

/* A value whose text takes at least this many rows, and that no renderer can
   draw: two of its strings don't fit on one row. */
let tall_text = (lines: int): Exp.t =>
  G.list_lit(List.init(lines, ~f=_ => G.string(String.make(60, 'a'))));

let card: Exp.t = CardSyntax.card_to_exp((Hearts, Ace));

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
        List.iter(
          [(0, "text", 1), (1, "table", 0)], ~f=((focus, live, n)) =>
          check(
            int,
            "beside each other, with the focus on the " ++ live,
            n,
            in_window(Many, () =>
              resizes(
                probe(~focus, [G.list_lit([]), table(1)]),
                model_of("table"),
              )
            ),
          )
        );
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
      "closing another probe's drawer leaves focus where it was",
      `Quick,
      () => {
        /* A page whose focus is in the element of this id; pressing the
           chevron of the probe, whose caret is elsewhere, then rendering,
           which may drop focus. */
        let info = probe([table(2)]);
        let focus_after = (~dropped, focused: string): string => {
          open Js_of_ocaml;
          let page =
            Js.Unsafe.fun_call(
              Js.Unsafe.eval_string(
                {|(focused => {
                  const page = {};
                  const el = id => ({id, isConnected: true,
                    closest: s => s === "#" + id ? {} : null,
                    focus() { page.active = this; }});
                  const all = {};
                  page.get = id => all[id] ??= el(id);
                  page.active = page.get(focused);
                  return page;
                })|},
              ),
              [|Js.Unsafe.inject(Js.string(focused))|],
            );
          let active = () => Js.Unsafe.get(page, "active");
          let show_focus = f =>
            FakePage.with_props(
              FakePage.document(),
              [
                ("activeElement", active()),
                ("getElementById", Js.Unsafe.get(page, "get")),
              ],
              f,
            );
          show_focus(() => {
            let chevron =
              view(info, model_of("table")).offside
              |> Option.value_exn
              |> H.unsafe_convert_exn
              |> H.select_first_exn(~selector=".drawer-mode-toggle");
            let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
            let press =
              H.trigger(
                chevron,
                ~extra_fields=[
                  ("preventDefault", nothing),
                  ("stopPropagation", nothing),
                ],
              );
            press(~event_name="onmousedown");
            press(~event_name="onpointerdown");
          });
          if (dropped) {
            Js.Unsafe.set(page, "active", Js.null);
          };
          show_focus(() => ignore(FocusEffect.execute(): bool));
          Js.to_string(Js.Unsafe.get(active(), "id"));
        };
        List.iter(
          [
            "active-code-editor",
            "another-probe",
            "text-field",
            Id.cls(info.id),
          ],
          ~f=focused => {
            check(
              string,
              focused,
              focused,
              focus_after(~dropped=false, focused),
            );
            check(
              string,
              focused ++ ", moved by the render",
              focused,
              focus_after(~dropped=true, focused),
            );
          },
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
          sample_ids(many, ".rich-sample"),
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
      "in Many mode a sample without a table keeps its place, as text",
      `Quick,
      () =>
      List.iter(
        [0, 1, 2],
        ~f=focus => {
          let msg = Printf.sprintf("focus on %d: %s", focus);
          let info = probe(~focus, [G.list_lit([]), table(1), table(2)]);
          let model = model_of("table");
          let many = in_window(Many, () => drawer(info, model));
          check(
            list(string),
            msg("every sample, in order"),
            ["0", "1", "2"],
            sample_ids(many, ".rich-sample"),
          );
          check(
            list(string),
            msg("the focused one is live"),
            [string_of_int(focus)],
            sample_ids(many, ".rich-sample.live.indicated-sample"),
          );
          let places = H.select(many, ~selector=".rich-sample");
          check(
            list(int),
            msg("which are tables"),
            [0, 1, 1],
            List.map(places, ~f=count(_, "table")),
          );
          check(
            string,
            msg("the other's text"),
            "[]",
            H.select_first_exn(places |> List.hd_exn, ~selector=".value")
            |> H.inner_text,
          );
          check(
            int,
            msg("rows of the tallest"),
            3,
            in_window(Many, () => drawer_rows(info, model)),
          );
          let single = in_window(Single, () => drawer(info, model));
          check(
            pair(int, int),
            msg("One mode: tables and texts"),
            focus == 0 ? (0, 1) : (1, 0),
            (count(single, "table"), count(single, ".sample")),
          );
        },
      )
    ),
    test_case(
      "a click on a sample without a table focuses it",
      `Quick,
      () => {
        let focused = ref([]);
        let parent = (action: ProjectorBase.external_action) => {
          focused := [action, ...focused^];
          Ui_effect.Ignore;
        };
        let info = probe(~focus=1, [G.list_lit([]), table(1)]);
        let many =
          in_window(Many, () => drawer(~parent, info, model_of("table")));
        /* drawing makes some of the probe's effects ahead of time */
        focused := [];
        many
        |> H.select_first_exn(~selector=".rich-sample:not(.live) .value")
        |> H.trigger(
             ~event_name="onpointerdown",
             ~extra_fields=[("button", js(0)), ...no_modifiers],
           );
        let sample = List.hd_exn((info.dynamics |> Option.value_exn).samples);
        check(
          bool,
          "captured",
          true,
          switch (focused^) {
          | [SampleFocus(Capture(capture, _))] =>
            Poly.equal(capture, Sample.capture_of_sample(sample))
          | _ => false
          },
        );
      },
    ),
    test_case(
      "in Many mode a tall text counts for the drawer's height",
      `Quick,
      () => {
        let rows = (rid, values) =>
          in_window(Many, () => drawer_rows(probe(values), model_of(rid)));
        let text = tall_text(7);
        let text_rows = drawer_rows(probe([text]), model_of("drawer"));
        check(bool, "taller than a card", true, text_rows > 4);
        check(
          int,
          "by a table",
          text_rows,
          rows("table", [table(1), text]),
        );
        /* the card's trigger leaves the drawer closed */
        let info = probe([card, text]);
        let cards = model_of("card") |> update(info, SetDrawerMode(true));
        in_window(
          Many,
          () => {
            check(int, "by a card", text_rows, drawer_rows(info, cards));
            check(
              int,
              "and the card stays in its chip",
              1,
              count(drawer(info, cards), ".sample .value-rich"),
            );
          },
        );
      },
    ),
    test_case(
      "text beside a table is the outline of a drawer without tables",
      `Quick,
      () => {
        let info = probe([table(1), tall_text(20)]);
        let update_all = (model, actions) =>
          List.fold(actions, ~init=model, ~f=(model, a) =>
            update(info, a, model)
          );
        let outline = model =>
          in_window(Many, () => drawer(info, model))
          |> H.select_first_exn(~selector=".sample[data-sample-id=\"1\"]");
        let html = model => H.to_string_html(outline(model));
        let rows = model => in_window(Many, () => drawer_rows(info, model));
        let same = (msg, actions) => {
          let mixed = update_all(model_of("table"), actions);
          let plain = update_all(model_of("drawer"), actions);
          check(string, msg ++ ": outline", html(plain), html(mixed));
          /* the table takes two rows, its text one */
          check(int, msg ++ ": rows", max(2, rows(plain)), rows(mixed));
          mixed;
        };
        let initial = same("as opened", []);
        let folded = same("folded", [SetFold("", false)]);
        check(
          int,
          "folded: one summary",
          1,
          count(outline(folded), ".summary"),
        );
        let narrow = same("narrower", [SetDrawerWidth(30, None)]);
        check(
          bool,
          "narrower: differs",
          false,
          String.equal(html(initial), html(narrow)),
        );
        let taller = same("dragged taller", [SetDrawerRows(25, None)]);
        check(
          bool,
          "taller: more rows",
          true,
          rows(taller) > rows(initial),
        );
        let shorter = same("dragged shorter", [SetDrawerRows(5, None)]);
        check(bool, "shorter: within", true, rows(shorter) <= 5);
        /* opening a leaf by hand passes the cap, and the drawer scrolls */
        let opened =
          same(
            "opened by hand",
            [SetDrawerRows(5, None), SetFold("", true), ShowItems("", 20)],
          );
        check(int, "opened by hand: the cap", 5, rows(opened));
        check(
          int,
          "opened by hand: scrolls",
          1,
          count(
            in_window(Many, () => drawer(info, opened)),
            ".rich-drawer.overflowing",
          ),
        );
      },
    ),
    test_case(
      "when no sample has a table the drawer is the one without a renderer",
      `Quick,
      () => {
        let info =
          probe(~focus=1, [G.list_lit([]), tall_text(3), G.int(1)]);
        let plain = plain |> update(info, ToggleDrawerMode);
        let model = model_of("table");
        List.iter([Sample.Window.Single, Many], ~f=window =>
          in_window(
            window,
            () => {
              let mode = Sample.Window.show_mode(window);
              check(
                int,
                mode ++ ": height",
                drawer_rows(info, plain),
                drawer_rows(info, model),
              );
              check(
                list(string),
                mode ++ ": samples",
                switch (window) {
                | Single => ["1"]
                | Many => ["0", "1", "2"]
                },
                sample_ids(drawer(info, model), ".sample"),
              );
              check(
                int,
                mode ++ ": no rich view around them",
                0,
                count(drawer(info, model), ".rich-drawer"),
              );
            },
          )
        );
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
