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
    ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
    List.init(rows, ~f=n =>
      G.parens(G.tuple_entries([G.labeled("x", G.int(n))]))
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
    utility: ProjectorInfo.utility_shown,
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
    (~parent=_ => Ui_effect.Ignore, ~indication=None, info, model)
    : ProjectorBase.View.t =>
  ProbeProj.M.view({
    model,
    info,
    local: _ => Ui_effect.Ignore,
    parent,
    view_typ: ProjectorStubs.view_typ,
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
  G.list_lit(
    ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
    List.init(lines, ~f=_ => G.string(String.make(60, 'a'))),
  );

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

let click_fold = (view, key) => {
  module Js = Js_of_ocaml.Js;
  let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
  view
  |> H.select_first_exn(
       ~selector=".disclosure[data-fold-head='" ++ key ++ "']",
     )
  |> H.trigger(
       ~event_name="onclick",
       ~extra_fields=[
         (
           "currentTarget",
           Js.Unsafe.inject(
             Js.Unsafe.obj([|
               ("closest", Js.Unsafe.inject(Js.wrap_callback(_ => Js.null))),
             |]),
           ),
         ),
         ("altKey", Js.Unsafe.inject(Js._false)),
         ("metaKey", Js.Unsafe.inject(Js._false)),
         ("shiftKey", Js.Unsafe.inject(Js._false)),
         ("ctrlKey", Js.Unsafe.inject(Js._false)),
         ("stopPropagation", nothing),
         ("preventDefault", nothing),
       ],
     );
};

/* A fold changes the actual drawer and the height reserved for it together. */
let fold_and_measure = () => {
  let small = probe([G.module_([Mod.fresh(ModVal("x", G.int(7)))])]);
  let short = plain |> update(small, SetDrawerMode(true));
  check(
    int,
    "complete rows have no disclosure",
    0,
    count(drawer(small, short), ".disclosure"),
  );
  let inner =
    G.module_([Mod.fresh(ModVal("x", G.string(String.make(88, 'x'))))]);
  let info = probe([G.module_([Mod.fresh(ModVal("N", inner))])]);
  let model = plain |> update(info, SetDrawerMode(true));
  let click = key => click_fold(drawer(info, model), key);
  let height = expected => {
    check(int, "rows reserved", expected, drawer_rows(info, model));
    check(
      int,
      "rows drawn",
      expected,
      count(drawer(info, model), ".fold-row"),
    );
  };
  height(5);
  click("0");
  height(3);
  click("");
  height(1);
  click("");
  height(3);
  click("0");
  height(5);
};

/* Folding a non-table text sample in a Many-mode rich drawer persists. */
let fold_beside_table_in_many_mode = () => {
  module Js = Js_of_ocaml.Js;
  let inner =
    G.module_([Mod.fresh(ModVal("x", G.string(String.make(88, 'x'))))]);
  let m = G.module_([Mod.fresh(ModVal("N", inner))]);
  let info = probe([table(1), m]);
  let model = model_of("table");
  in_window(
    Many,
    () => {
      let click = key => {
        let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
        drawer(info, model)
        |> H.select_first_exn(
             ~selector=".disclosure[data-fold-head='" ++ key ++ "']",
           )
        |> H.trigger(
             ~event_name="onclick",
             ~extra_fields=[
               (
                 "currentTarget",
                 Js.Unsafe.inject(
                   Js.Unsafe.obj([|
                     (
                       "closest",
                       Js.Unsafe.inject(Js.wrap_callback(_ => Js.null)),
                     ),
                   |]),
                 ),
               ),
               ("altKey", Js.Unsafe.inject(Js._false)),
               ("metaKey", Js.Unsafe.inject(Js._false)),
               ("shiftKey", Js.Unsafe.inject(Js._false)),
               ("ctrlKey", Js.Unsafe.inject(Js._false)),
               ("stopPropagation", nothing),
               ("preventDefault", nothing),
             ],
           );
      };
      let height = (name, ~reserved, ~drawn) => {
        check(int, name ++ " reserved", reserved, drawer_rows(info, model));
        check(
          int,
          name ++ " drawn",
          drawn,
          count(drawer(info, model), ".fold-row"),
        );
      };
      height("all open", ~reserved=5, ~drawn=5);
      click("0");
      height("nested folded", ~reserved=3, ~drawn=3);
      click("");
      height("root folded", ~reserved=2, ~drawn=1);
      click("");
      height("root open again", ~reserved=3, ~drawn=3);
      click("0");
      height("nested open again", ~reserved=5, ~drawn=5);
    },
  );
};

/* Keyboard activation, pagination (.more), pointer guards and refocus. */
let outline_keyboard_pagination_and_refocus = () => {
  module Js = Js_of_ocaml.Js;
  let items =
    List.init(25, ~f=i =>
      Mod.fresh(ModVal("m" ++ Int.to_string(i), G.int(i)))
    );
  let info = probe([G.module_(items)]);
  let model = plain |> update(info, SetDrawerMode(true));
  let focused = ref(None);
  let frames = ref([]);
  let make_root = (~has_more) => {
    let mk_target = tag =>
      Js.some(
        Js.Unsafe.obj([|
          (
            "focus",
            Js.Unsafe.inject(Js.wrap_callback(_ => focused := Some(tag))),
          ),
        |]),
      );
    let query = selector => {
      let s = Js.to_string(selector);
      if (has_more && String.is_prefix(s, ~prefix=".more")) {
        mk_target("more");
      } else if (String.is_prefix(s, ~prefix=".disclosure")) {
        mk_target("disclosure");
      } else {
        Js.null;
      };
    };
    Js.Unsafe.obj([|
      ("querySelector", Js.Unsafe.inject(Js.wrap_callback(query))),
    |]);
  };
  let flush_frames = () => {
    while (!List.is_empty(frames^)) {
      let todo = List.rev(frames^);
      frames := [];
      List.iter(todo, ~f=cb => ignore(Js.Unsafe.fun_call(cb, [||])));
    };
  };
  let with_raf = f =>
    FakePage.with_props(
      FakePage.window,
      [
        (
          "requestAnimationFrame",
          Js.Unsafe.inject(
            Js.wrap_callback(cb => frames := [cb, ...frames^]),
          ),
        ),
      ],
      f,
    );
  let target_in = root =>
    Js.Unsafe.obj([|
      ("closest", Js.Unsafe.inject(Js.wrap_callback(_ => Js.some(root)))),
    |]);
  let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
  let key_evt = (~shift=false, ~root, key) => [
    ("key", Js.Unsafe.inject(Js.string(key))),
    ("code", Js.Unsafe.inject(Js.string(key))),
    ("currentTarget", Js.Unsafe.inject(target_in(root))),
    ("altKey", Js.Unsafe.inject(Js._false)),
    ("metaKey", Js.Unsafe.inject(Js._false)),
    ("shiftKey", Js.Unsafe.inject(Js.bool(shift))),
    ("ctrlKey", Js.Unsafe.inject(Js._false)),
    ("stopPropagation", nothing),
    ("preventDefault", nothing),
  ];
  let more_node = () =>
    drawer(info, model) |> H.select_first_exn(~selector=".more");
  check(
    option(string),
    "initial more aria-label",
    Some("13 more members"),
    attribute(more_node(), "aria-label"),
  );
  /* Pointerdown stops propagation for bare primary button and ignores Shift. */
  let stopped = ref(false);
  let record_stop = Js.Unsafe.inject(Js.wrap_callback(() => stopped := true));
  let fire_pointerdown = (~shift, ~button) => {
    stopped := false;
    more_node()
    |> H.trigger(
         ~event_name="onpointerdown",
         ~extra_fields=[
           ("button", Js.Unsafe.inject(button)),
           ("altKey", Js.Unsafe.inject(Js._false)),
           ("metaKey", Js.Unsafe.inject(Js._false)),
           ("shiftKey", Js.Unsafe.inject(Js.bool(shift))),
           ("ctrlKey", Js.Unsafe.inject(Js._false)),
           ("stopPropagation", record_stop),
         ],
       );
    stopped^;
  };
  check(
    bool,
    "bare primary pointerdown stops propagation",
    true,
    fire_pointerdown(~shift=false, ~button=0),
  );
  check(
    bool,
    "Shift pointerdown passes through for resize",
    false,
    fire_pointerdown(~shift=true, ~button=0),
  );
  stopped := false;
  more_node()
  |> H.trigger(
       ~event_name="ondblclick",
       ~extra_fields=[("stopPropagation", record_stop)],
     );
  check(bool, "double click stops propagation", true, stopped^);
  with_raf(() => {
    /* Non-activation and modified keys do nothing. */
    let root_more = make_root(~has_more=true);
    more_node()
    |> H.trigger(
         ~event_name="onkeydown",
         ~extra_fields=key_evt(~shift=true, ~root=root_more, "Enter"),
       );
    check(
      int,
      "Shift+Enter ignored",
      15,
      count(drawer(info, model), ".fold-row"),
    );
    more_node()
    |> H.trigger(
         ~event_name="onkeydown",
         ~extra_fields=key_evt(~root=root_more, "a"),
       );
    check(
      int,
      "other key ignored",
      15,
      count(drawer(info, model), ".fold-row"),
    );
    /* Enter opens the second page (24 items + 1 remaining) and keeps focus on .more. */
    more_node()
    |> H.trigger(
         ~event_name="onkeydown",
         ~extra_fields=key_evt(~root=root_more, "Enter"),
       );
    flush_frames();
    check(
      option(string),
      "refocus stays on .more while pages remain",
      Some("more"),
      focused^,
    );
    check(
      option(string),
      "second page aria-label",
      Some("1 more member"),
      attribute(more_node(), "aria-label"),
    );
    /* Space opens the final page; .more disappears so refocus returns to .disclosure. */
    focused := None;
    let root_done = make_root(~has_more=false);
    more_node()
    |> H.trigger(
         ~event_name="onkeydown",
         ~extra_fields=key_evt(~root=root_done, " "),
       );
    flush_frames();
    check(
      option(string),
      "refocus returns to parent .disclosure when last .more vanishes",
      Some("disclosure"),
      focused^,
    );
    check(int, "no .more left", 0, count(drawer(info, model), ".more"));
    check(
      int,
      "all 25 members plus opener and closer",
      27,
      count(drawer(info, model), ".fold-row"),
    );
  });
};

/* Multi-line leaves draw through .fold-pretty and fold/unfold via keyboard. */
let outline_pretty_leaf_in_drawer = () => {
  module Js = Js_of_ocaml.Js;
  let long_fn =
    G.fn(
      IdTagged.FreshGrammar.Pat.var("x"),
      G.if_(
        G.var("x"),
        G.string(String.make(40, 'a')),
        G.string(String.make(40, 'b')),
      ),
      None,
      None,
    );
  let info = probe([long_fn]);
  let model = plain |> update(info, SetDrawerMode(true));
  let d = drawer(info, model);
  check(int, "renders .fold-pretty", 1, count(d, ".fold-pretty"));
  let head = H.select_first_exn(d, ~selector=".disclosure");
  check(
    option(string),
    "empty-label fold head aria-label",
    Some("Collapse this entry"),
    attribute(head, "aria-label"),
  );
  let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
  let no_root =
    Js.Unsafe.obj([|
      ("closest", Js.Unsafe.inject(Js.wrap_callback(_ => Js.null))),
    |]);
  head
  |> H.trigger(
       ~event_name="onkeydown",
       ~extra_fields=[
         ("key", Js.Unsafe.inject(Js.string(" "))),
         ("code", Js.Unsafe.inject(Js.string("Space"))),
         ("currentTarget", Js.Unsafe.inject(no_root)),
         ("altKey", Js.Unsafe.inject(Js._false)),
         ("metaKey", Js.Unsafe.inject(Js._false)),
         ("shiftKey", Js.Unsafe.inject(Js._false)),
         ("ctrlKey", Js.Unsafe.inject(Js._false)),
         ("stopPropagation", nothing),
         ("preventDefault", nothing),
       ],
     );
  check(int, "folded to 1 row", 1, drawer_rows(info, model));
  check(
    int,
    "no .fold-pretty when folded",
    0,
    count(drawer(info, model), ".fold-pretty"),
  );
};

let tests = (
  "ProbeDrawer",
  [
    test_case("fold_and_measure", `Quick, fold_and_measure),
    test_case(
      "fold_beside_table_in_many_mode",
      `Quick,
      fold_beside_table_in_many_mode,
    ),
    test_case(
      "outline_keyboard_pagination_and_refocus",
      `Quick,
      outline_keyboard_pagination_and_refocus,
    ),
    test_case(
      "outline_pretty_leaf_in_drawer",
      `Quick,
      outline_pretty_leaf_in_drawer,
    ),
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
    test_case("a drawer never takes more rows than its cap", `Quick, () =>
      check(
        int,
        "rows",
        ProbeProj.DrawerHeight.max_rows,
        drawer_rows(probe([table(40)]), model_of("table")),
      )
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
        let focus_after =
            (~in_other_cell=false, ~indication, ~dropped, focused: string)
            : string => {
          open Js_of_ocaml;
          let page =
            Js.Unsafe.fun_call(
              Js.Unsafe.eval_string(
                {|((focused, probe, in_other_cell) => {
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
                  /* the probe's double, in another cell; the render replaces it */
                  if (in_other_cell) {
                    page.active = {id: probe, isConnected: false};
                    page.chevron = {closest: () => ({contains: () => false})};
                  }
                  return page;
                })|},
              ),
              [|
                Js.Unsafe.inject(Js.string(focused)),
                Js.Unsafe.inject(Js.string(Id.cls(info.id))),
                Js.Unsafe.inject(Js.bool(in_other_cell)),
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
        check(
          string,
          "the same probe in another cell",
          Id.cls(info.id),
          focus_after(
            ~in_other_cell=true,
            ~indication=None,
            ~dropped=true,
            "",
          ),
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
        /* the focus moves while the menu of the first is open */
        let moved = probe(~focus=1, [table(1), table(5), table(3)]);
        check(
          int,
          "no menu in a preview",
          0,
          count(
            with_menu(column_menu(~scope="0", moved), () =>
              in_window(Many, () => drawer(moved, model))
            ),
            ".column-menu",
          ),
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
      "in Many mode the live table is whole, and a preview as tall as the drawer",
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
        let live = cells_of =>
          cells(H.select_first_exn(cells_of, ~selector=".rich-sample.live"));
        let left_out = drawer =>
          H.select(drawer, ~selector=".rows-left-out")
          |> List.map(~f=H.inner_text);
        let rows = ProbeProj.DrawerHeight.max_rows;
        let small = drawn(3, 3);
        check(int, "3 x 3: all of them", 9, cells(small));
        check(list(string), "3 x 3: none left out", [], left_out(small));
        let large = drawn(10, 100);
        check(int, "10 x 100: the live one is whole", 100, live(large));
        /* beside the header, and the line that says so */
        let preview = rows - 2;
        check(int, "10 x 100", 100 + 9 * preview, cells(large));
        check(
          list(string),
          "10 x 100: what the previews say",
          List.init(9, ~f=_ => Printf.sprintf("+%d rows", 100 - preview)),
          left_out(large),
        );
        check(
          int,
          "10 x 300: the previews are no longer",
          9 * preview,
          cells(drawn(10, 300)) - 300,
        );
        check(
          int,
          "focus on 8: is whole at once",
          100,
          live(drawn(~focus=8, 10, 100)),
        );
        check(
          list(string),
          "as tall as the drawer: whole",
          [],
          left_out(drawn(2, rows - 1)),
        );
        let single =
          in_window(Single, () =>
            drawer(probe([table(100)]), model_of("table"))
          );
        check(int, "One mode: all rows", 100, cells(single));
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
        let record = (~lexeme=?, ()) =>
          G.tuple_entries([
            G.labeled(
              ~label_ann={
                ...IdTagged.IdTag.fresh(),
                lexeme,
              },
              "x",
              G.int(1),
            ),
          ]);
        let plain = record();
        ignore(of_values([plain]));
        let kept_plain = value =>
          phys_equal(plain, List.hd_exn(of_values([value])));
        check(bool, "a record", true, kept_plain(record()));
        check(
          bool,
          "one whose label is written another way",
          false,
          kept_plain(record(~lexeme="`x`", ())),
        );
        /* two cells take turns to draw the probe, and are evaluated anew */
        let cells = () =>
          List.map([3, 4], ~f=rows => of_values([table(rows)]));
        check(
          bool,
          "each cell's",
          true,
          List.equal(List.equal(phys_equal), cells(), cells()),
        );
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
          let info =
            probe(
              ~focus,
              [
                G.list_lit(
                  ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
                  [],
                ),
                table(1),
                table(2),
              ],
            );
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
        let info =
          probe(
            ~focus=1,
            [
              G.list_lit(~ty=IdTagged.FreshGrammar.Typ.unknown(Internal), []),
              table(1),
            ],
          );
        in_window(Many, () => drawer(~parent, info, model_of("table")))
        |> H.select_first_exn(~selector=".rich-sample:not(.live)")
        |> H.trigger(~event_name="onpointerdown");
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
        let text_rows = ProbeProj.DrawerHeight.compute(probe([text]));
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
      "when no sample has a table the drawer is the one without a renderer",
      `Quick,
      () => {
        let info =
          probe(
            ~focus=1,
            [
              G.list_lit(~ty=IdTagged.FreshGrammar.Typ.unknown(Internal), []),
              tall_text(3),
              G.int(1),
            ],
          );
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
        let menu_id = (info: ProjectorBase.info, focus): string =>
          with_menu(column_menu(~scope=string_of_int(focus), info), () =>
            in_window(Many, () => drawer(info, model_of("table")))
          )
          |> H.select_first_exn(~selector=".column-menu")
          |> attribute(_, "id")
          |> Option.value_exn;
        let ids =
          List.concat_map(
            [0, 1],
            ~f=focus => {
              let info = probe(~focus, [table(1), table(2)]);
              let another = {
                ...info,
                id: Id.mk_str("another probe"),
              };
              [menu_id(info, focus), menu_id(another, focus)];
            },
          );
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
        check(
          option(string),
          "opens where there is room, once it is on the page",
          Some("true"),
          attribute(menu, "data-float-flip"),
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
      "the projector with the open menu is marked, in the active editor only",
      `Quick,
      () => {
        let info = probe([table(1)]);
        let marked = (~editor_active) => {
          let (node, _) =
            Web.ProjectorView.split_views(
              _ => Ui_effect.Ignore,
              Ui_effect.Ignore,
              ~globals=
                Web.Globals.Model.init(
                  ~settings={
                    ...Web.Settings.Model.init,
                    core: CoreSettings.on,
                  },
                  (),
                ),
              ~skip_inline=false,
              {
                p:
                  ProjectorCore.mk(
                    ~id=info.id,
                    Probe,
                    Piece.Secondary({
                      id: Id.mk(),
                      content: Whitespace(" "),
                    }),
                    Sexplib.Sexp.to_string(ProbeProj.M.sexp_of_model(plain)),
                  ),
                info,
                measurement: {
                  origin: Util.Point.zero,
                  last: Util.Point.zero,
                },
                offside_base: 0,
                status: {
                  kind: Probe,
                  sort: Exp,
                  editor_active,
                  indication: None,
                  selected: false,
                  error: false,
                  warning: false,
                },
                statics_map: Statics.Map.empty,
                dynamics_map: Dynamics.Map.empty,
                sample_focus: Sample.Focus.init,
                elaborated: None,
              },
              [info.id],
            );
          H.unsafe_convert_exn(node) |> H.has_class(~cls="has-open-menu");
        };
        check(bool, "no menu", false, marked(~editor_active=true));
        with_menu(
          column_menu(info),
          () => {
            check(bool, "its menu", true, marked(~editor_active=true));
            check(
              bool,
              "another cell's menu",
              false,
              marked(~editor_active=false),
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
    test_case(
      "drawer shows no _= in finished tuple values and keeps it when unfinished",
      `Quick,
      () => {
        let eval_value = src => {
          let z = Parser.to_zipper(~root=Exp, src) |> Option.value_exn;
          let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
          let (_, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
          fst(Evaluator.evaluate(~env=Builtins.env_init, elab));
        };
        let drawer_text = value => {
          let info = probe([value]);
          let model = update(info, SetDrawerMode(true), plain);
          drawer(info, model)
          |> H.select_first_exn(~selector=".value")
          |> H.inner_text;
        };
        check(
          string,
          "finished tuple value in drawer",
          "(a = 1, 2)",
          drawer_text(eval_value("let p : (a=Int, Int) = (1, _=2) in p")),
        );
        check(
          string,
          "extended tuple value in drawer",
          "(name = \"Alice\", age = 30, \"Engineer\")",
          drawer_text(
            eval_value(
              {|let base = (name="Alice", age=30) in base ... (_="Engineer")|},
            ),
          ),
        );
        check(
          string,
          "tuple with hole in drawer drops _=",
          "(1, ?)",
          drawer_text(eval_value("(1, _=?)")),
        );
        check(
          string,
          "tuple with label hole in drawer keeps _=",
          "(? = 1, _ = 2)",
          drawer_text(eval_value("(?=1, _=2)")),
        );
      },
    ),
  ],
);
