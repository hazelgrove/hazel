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
    (
      ~local=_ => Ui_effect.Ignore,
      ~parent=_ => Ui_effect.Ignore,
      ~indication=None,
      info,
      model,
    )
    : ProjectorBase.View.t =>
  ProbeProj.M.view({
    model,
    info,
    local,
    parent,
    view_seg:
      (
        ~background as _=?,
        ~classes as _=?,
        ~text_only as _=?,
        ~bare as _=?,
        _,
        seg,
      ) =>
      Virtual_dom.Vdom.Node.text(Printer.of_segment(~holes="?", seg)),
    status: {
      kind: Probe,
      sort: Exp,
      editor_active: true,
      indication,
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

let run: Ui_effect.t(unit) => unit = Ui_effect.Expert.handle(~on_exn=raise);

/* [f] while this menu is open. */
let with_menu = (menu: Util.OpenMenu.owner, f: unit => 'a): 'a => {
  run(Util.OpenMenu.toggle(menu));
  Exn.protect(~f, ~finally=() => run(Util.OpenMenu.close(menu)));
};
/* The menu of the first column of a probe's table. */
let column_menu = (~scope="", info: ProjectorBase.info): Util.OpenMenu.owner =>
  TableRenderer.column_menu(info.id, ~scope, 0);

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
      "the chevron leaves focus where it was",
      `Quick,
      () => {
        /* A page whose focus is in the element of this id; pressing the
           probe's chevron, with the caret on the probe or not, then rendering,
           which may drop focus. */
        let info = probe([table(2)]);
        let focus_after = (~indication, ~dropped, focused: string): string => {
          open Js_of_ocaml;
          let page =
            Js.Unsafe.fun_call(
              Js.Unsafe.eval_string(
                {|((focused, probe) => {
                  const page = {};
                  const el = id => ({id, isConnected: true,
                    focus() { page.active = this; }});
                  const all = {};
                  const get = id => all[id] ??= el(id);
                  /* the probe's element, in the selected cell */
                  page.query = s =>
                    s === `.code-editor.selected [id='${probe}']` ? get(probe) : null;
                  page.chevron = {closest: () => ({contains: e => e.id === probe})};
                  page.active = get(focused);
                  return page;
                })|},
              ),
              [|
                Js.Unsafe.inject(Js.string(focused)),
                Js.Unsafe.inject(Js.string(Id.cls(info.id))),
              |],
            );
          let active = () => Js.Unsafe.get(page, "active");
          let show_focus = f =>
            FakePage.with_props(
              FakePage.document(),
              [
                ("activeElement", active()),
                ("querySelector", Js.Unsafe.get(page, "query")),
              ],
              f,
            );
          show_focus(() => {
            let chevron =
              view(~indication, info, model_of("table")).offside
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
                  ("target", Js.Unsafe.get(page, "chevron")),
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
          List.cartesian_product(
            [
              "active-code-editor",
              "another-probe",
              "text-field",
              Id.cls(info.id),
            ],
            [None, Some(Util.Direction.Left)],
          ),
          ~f=((focused, indication)) => {
            let msg =
              focused
              ++ (Option.is_some(indication) ? ", caret on the probe" : "");
            check(
              string,
              msg,
              focused,
              focus_after(~indication, ~dropped=false, focused),
            );
            check(
              string,
              msg ++ ", moved by the render",
              focused,
              focus_after(~indication, ~dropped=true, focused),
            );
          },
        );
      },
    ),
    test_case(
      "a click focuses a probe in the cell it selects, not its double",
      `Quick,
      () => {
        /* Exercises draw the same probe in two cells. A click runs before the
           cell it selects is drawn so: only the next render can tell. */
        open Js_of_ocaml;
        let id = Id.mk_str("drawn twice");
        let focused = ref("nothing");
        let probe_in = (cell: string) =>
          Js.some(
            Js.Unsafe.obj([|
              (
                "focus",
                Js.Unsafe.inject(Js.wrap_callback(() => focused := cell)),
              ),
            |]),
          );
        let when_selected = (cell: string, f) =>
          FakePage.with_props(
            FakePage.document(),
            [
              (
                "getElementById",
                Js.Unsafe.inject(
                  Js.wrap_callback(_ => probe_in("first cell")),
                ),
              ),
              (
                "querySelector",
                Js.Unsafe.inject(
                  Js.wrap_callback(selector =>
                    String.is_substring(
                      Js.to_string(selector),
                      ~substring=".code-editor.selected",
                    )
                      ? probe_in(cell) : probe_in("first cell")
                  ),
                ),
              ),
            ],
            f,
          );
        when_selected("cell before", () =>
          (ProbeProj.M.focusable.pointer |> Option.value_exn)(id)
        );
        check(string, "not yet", "nothing", focused^);
        when_selected("cell clicked", () =>
          ignore(FocusEffect.execute(): bool)
        );
        check(string, "after the render", "cell clicked", focused^);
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
        let model = model_of("table");
        let many =
          with_menu(column_menu(~scope="0", info), () =>
            in_window(Many, () => drawer(info, model))
          );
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
      "Many mode draws no more cells for longer tables and more samples",
      `Quick,
      () => {
        let drawn = (~focus=0, samples, rows) => {
          let info = probe(~focus, List.init(samples, ~f=_ => table(rows)));
          in_window(Many, () => drawer(info, model_of("table")));
        };
        /* `table` has one column; the live table has one more, for its + */
        let cells = drawer =>
          H.select(drawer, ~selector="td .value")
          |> List.count(~f=cell => !String.is_empty(H.inner_text(cell)));
        let small = drawn(3, 3);
        check(int, "3 x 3: all of them", 9, cells(small));
        let large = drawn(30, 100);
        check(int, "30 x 100: places", 30, count(large, ".rich-sample"));
        let budget = 8 * 20;
        check(bool, "30 x 100: cells", true, cells(large) <= budget);
        check(
          bool,
          "30 x 100: with what keeps the place of the others",
          true,
          count(large, "td") <= 2 * budget,
        );
        check(
          int,
          "30 x 1000: no more",
          cells(large),
          cells(drawn(30, 1000)),
        );
        let far = drawn(~focus=25, 30, 100);
        check(bool, "focus on 25: cells", true, cells(far) <= budget);
        check(
          bool,
          "focus on 25: is drawn",
          true,
          cells(H.select_first_exn(far, ~selector=".rich-sample.live")) > 0,
        );
        let single =
          in_window(Single, () =>
            drawer(probe([table(100)]), model_of("table"))
          );
        check(int, "One mode: all rows", 100, cells(single));
      },
    ),
    test_case(
      "the drawer's window moves only when something else shows",
      `Quick,
      () => {
        open Util.DrawerWindow;
        let window = testable(pp_window, equal_window);
        let range = testable(pp_range, equal_range);
        let at = (first, past, top, bottom): window => {
          samples: {
            first,
            past,
          },
          rows: {
            first: top,
            past: bottom,
          },
        };
        let drawn = at(2, 9, 0, 20);
        let same = (msg, shows) =>
          check(window, msg, drawn, follow(~shows, drawn));
        same("all of it", drawn);
        same("less", at(4, 7, 3, 18));
        same("off the page", at(0, 0, 3, 18));
        check(
          window,
          "a sample to the left",
          at(0, 6, 0, 24),
          follow(~shows=at(1, 4, 3, 18), drawn),
        );
        check(
          window,
          "a row below",
          at(2, 9, 34, 61),
          follow(~shows=at(4, 7, 40, 55), drawn),
        );
        let rows = (~whole=None, ~focused=false, index) =>
          rows_drawn(
            {
              window: drawn,
              whole,
            },
            ~index,
            ~sample=index,
            ~focused,
          );
        check(range, "a sample that shows", drawn.rows, rows(2));
        check(
          range,
          "one that doesn't",
          {
            first: 0,
            past: 0,
          },
          rows(9),
        );
        check(range, "focused", drawn.rows, rows(~focused=true, 9));
        check(
          bool,
          "whole",
          true,
          rows(~whole=Some(9), 9).past > 1_000_000,
        );
      },
    ),
    test_case(
      "an evaluation that changes nothing keeps the samples' values",
      `Quick,
      () => {
        let samples = values =>
          (probe(values).dynamics |> Option.value_exn).samples;
        let id = Id.mk_str("steady");
        let of_values = values =>
          ProbeProj.SteadyValues.of_samples(id, samples(values))
          |> List.map(~f=(s: Sample.t) => s.value);
        let first = table(3);
        let kept = (msg, expected, value) =>
          check(
            bool,
            msg,
            expected,
            phys_equal(first, List.hd_exn(of_values([value]))),
          );
        kept("the first", true, first);
        /* with ids of its own, as after an evaluation */
        kept("an equal one", true, table(3));
        kept(
          "one written another way",
          false,
          {
            ...table(3),
            annotation: {
              ...first.annotation,
              lexeme: Some("[ ]"),
            },
          },
        );
        ignore(of_values([first]));
        kept("another", false, table(4));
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
          with_menu(column_menu(probe([table(2)])), () =>
            drawer(probe([table(2)]), model_of("table"))
          )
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
        let sample =
          (info.dynamics |> Option.value_exn).samples |> List.hd_exn;
        let (inline, in_drawer) =
          with_menu(ProbeProj.sample_menu(info.id, sample), () =>
            (
              menu_of(view(info, plain).offside),
              menu_of(
                view(info, plain |> update(info, ToggleDrawerMode)).below,
              ),
            )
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
