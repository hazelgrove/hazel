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

/* A probe that sampled these values, one per call, with the focus on one and
   perhaps a pin on another. */
let probe = (~focus=0, ~pin=?, values: list(Exp.t)): ProjectorBase.info => {
  let stack = i => [frame("call" ++ string_of_int(i))];
  let call = i => CallStack.ids_of_stack(stack(i));
  let id = Id.mk_str("probe");
  {
    id,
    syntax: [],
    statics: Some(statics),
    dynamics: {
      let samples =
        List.mapi(values, ~f=(i, value): Sample.t =>
          {
            id: i,
            syntax_id: id,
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
        );
      let shown =
        Shown.of_run(
          {
            calls: call(focus),
            index: 0,
            probe: Some(id),
            pinned: Option.map(pin, ~f=call),
          },
          Id.Map.singleton(id, samples),
        );
      Shown.line(id, shown)
      |> Option.map(~f=(line): Dynamics.Info.t =>
           {
             samples,
             line,
             shown,
           }
         );
    },
    elaborated: None,
    program_value: false,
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

/* A program of one number, with that probe on it. */
let program = (~focus: Sample.Focus.t, model: ProbeProj.probe_model): Zipper.t => {
  let id = Id.mk_str("probe");
  let z =
    Zipper.unzip([
      Tile({
        id,
        form: Tok("1"),
        sort: Exp,
        shards: [0],
        children: [],
      }),
    ]);
  {
    ...z,
    refractors: {
      ...z.refractors,
      sample_focus: focus,
      manuals: [
        (
          id,
          {
            kind: Probe,
            model: Sexp.to_string(ProbeProj.sexp_of_probe_model(model)),
          },
        ),
      ],
    },
  };
};
let dynamics_of = (info: ProjectorBase.info): Dynamics.Info.t =>
  Option.value_exn(info.dynamics);
/* The rows reserved in the code of such a program. */
let reserved = (syntax: CachedSyntax.t): int =>
  Id.Map.find(syntax.refractor_rows, Id.mk_str("probe"))
  |> Option.value(~default=0);

let drawer_rows = (info, model): int =>
  switch (ProbeProj.M.placeholder(model, info).vertical) {
  | Tab(n) => n
  | Inline
  | Block(_) => 0
  };

let in_window =
    (
      ~auto_rich_default=ProbeProj.Settings.s^.auto_rich_default,
      window: Sample.Window.mode,
      f: unit => 'a,
    )
    : 'a => {
  let before = ProbeProj.Settings.s^;
  ProbeProj.Settings.s :=
    {
      ...before,
      window,
      auto_rich_default,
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
      read_only: false,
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

/* What a key with Shift, on the open drawer, does to the probe, and to what is
   around it. */
let shift_key =
    (key: string, info, model)
    : (list(ProbeProj.action), list(ProjectorBase.external_action)) => {
  let (actions, others) = (ref([]), ref([]));
  let local = action => {
    let action =
      ProbeProj.action_of_sexp(ProbeProj.M.sexp_of_action(action));
    actions := [action, ...actions^];
    Ui_effect.Ignore;
  };
  let parent = action => {
    others := [action, ...others^];
    Ui_effect.Ignore;
  };
  let ignore = js(Js_of_ocaml.Js.wrap_callback(() => ()));
  let probe =
    view(~local, ~parent, info, model).below
    |> Option.value_exn
    |> H.unsafe_convert_exn
    |> H.select_first_exn(~selector=".live-offside");
  /* the view has made the effect of a focus */
  others := [];
  H.trigger(
    probe,
    ~event_name="onkeydown",
    ~extra_fields=[
      ("key", js(Js_of_ocaml.Js.string(key))),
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
  (actions^, others^);
};

/* Each does this one thing, or nothing. */
let resizes = (info, model): int =>
  List.length(fst(shift_key("ArrowRight", info, model)));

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

let root_list: ValueOutline.path = {
  up: [],
  part: Some(List),
};

let card: Exp.t = CardSyntax.card_to_exp((Hearts, Ace));

/* A card needs the same space whether chosen by the user or recognized
   automatically, even when another call has focus. Text takes one row here. */
let auto_card = (window, values, ()) =>
  in_window(
    ~auto_rich_default=true,
    window,
    () => {
      let info = probe(values);
      let show = update(info, ToggleDrawerMode);
      let automatic = show(plain);
      let chosen = show(model_of("card"));
      let rows = drawer_rows(info, chosen);
      check(bool, "the chosen card spans rows", true, rows > 1);
      let expect = (model, cards, height) => {
        check(
          int,
          "cards shown",
          cards,
          count(drawer(info, model), ".card-scene"),
        );
        check(int, "reserved rows", height, drawer_rows(info, model));
      };
      expect(automatic, 1, rows);
      let text = update(info, ToggleAutoRich, automatic);
      expect(text, 0, 1);
      expect(update(info, ToggleAutoRich, text), 1, rows);
      in_window(
        ~auto_rich_default=false,
        window,
        () => {
          expect(automatic, 0, 1);
          expect(chosen, 1, rows);
        },
      );
    },
  );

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

/* Shift-drags of a sample's text through the handlers of the view, while the
   samples shown change: it sets the width that it did when pressed. */
type meanwhile =
  | Move(int)
  | OtherMode
  | PinOrUnpin
  | WidenProbe(int);
let a_drag_keeps_what_it_drags = {
  let show =
    fun
    | Move(n) => sprintf("to %d", n)
    | OtherMode => "One or Many"
    | PinOrUnpin => "pin or unpin"
    | WidenProbe(n) => sprintf("probe to %d", n);
  let nothing = js(Js_of_ocaml.Js.wrap_callback(_ => ()));
  /* what the handlers ask of the page; without its specimen a column is 10px
     wide */
  let element =
    js(
      Js_of_ocaml.Js.Unsafe.eval_string(
        {|(() => { const text = {classList: {contains: () => true},
             getBoundingClientRect: () => ({left: 0, top: 0})};
             // Handler.trigger proxies each object read anew. A function
             // keeps the identity of currentTarget between browser events.
             return Object.assign(function element() {}, {firstChild: text,
               querySelector: () => text, setPointerCapture: () => {},
               releasePointerCapture: () => {}, hasPointerCapture: () => true})})()|},
      ): Js_of_ocaml.Js.Unsafe.any,
    );
  let gen =
    QCheck.Gen.(
      oneof_weighted([
        (4, map(n => Move(n), oneof([20 -- 90, oneof_list([80, 84])]))),
        (1, return(OtherMode)),
        (1, return(PinOrUnpin)),
        (1, map(n => WidenProbe(n), oneof_list([60, 80, 84]))),
      ])
    );
  let run = ((many, steps)) => {
    let values = [tall_text(3), tall_text(4)];
    let model = ref(model_of("drawer"));
    let pinned = ref(false);
    let info = () => {
      let hidden = probe(~pin=1, values);
      let focused = probe(~focus=1, values);
      pinned^ ? hidden : focused;
    };
    let fire = (event, x) => {
      let local = action =>
        Ui_effect.of_thunk(() =>
          model := ProbeProj.M.update(model^, info(), action)
        );
      let texts =
        view(~local, info(), model^).below
        |> Option.value_exn
        |> H.unsafe_convert_exn
        |> H.select(~selector=".value");
      H.trigger(
        List.last_exn(texts),
        ~event_name=event,
        ~extra_fields=
          List.Assoc.add(
            no_modifiers,
            ~equal=String.equal,
            "shiftKey",
            js(Js_of_ocaml.Js._true),
          )
          @ [
            ("currentTarget", element),
            ("clientX", js(Js_of_ocaml.Js.float(Float.of_int(10 * x)))),
            ("clientY", js(Js_of_ocaml.Js.float(0.))),
            ("button", js(0)),
            ("buttons", js(1)),
            ("pointerId", js(1)),
            ("preventDefault", nothing),
            ("stopPropagation", nothing),
          ],
      );
    };
    /* the second sample is the first in One mode, which shows it alone */
    let owner: ProbeProj.DrawerWidth.owner = many ? Sample(1) : Probe;
    let widths = () => (
      ProbeProj.DrawerWidth.width(read(model^), Probe),
      List.Assoc.find(read(model^).sample_widths, 1, ~equal=Int.equal),
    );
    in_window(
      many ? Many : Single,
      () => {
        fire("onpointerdown", 80);
        List.for_all(
          steps,
          ~f=step => {
            let (probes, own) = widths();
            switch (step) {
            | Move(n) =>
              fire("onmousemove", n);
              switch (owner) {
              | Probe => Poly.equal(widths(), (n, own))
              | Sample(_) =>
                Poly.equal(widths(), (probes, n == probes ? None : Some(n)))
              };
            | OtherMode =>
              ProbeProj.Settings.go(ToggleWindow);
              true;
            | PinOrUnpin =>
              pinned := ! pinned^;
              true;
            | WidenProbe(n) =>
              model := update(info(), SetDrawerWidth(n), model^);
              true;
            };
          },
        );
      },
    );
  };
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="a drag keeps what it drags, whatever is shown meanwhile",
      ~count=100,
      QCheck.make(
        ~print=
          ((many, steps)) =>
            String.concat(
              ~sep=", ",
              [many ? "Many" : "One", ...List.map(steps, ~f=show)],
            ),
        QCheck.Gen.(pair(bool, list_size(1 -- 8, gen))),
      ),
      input => {
        let ok = ref(false);
        with_keyboard(_ => ok := run(input));
        ok^;
      },
    ),
  );
};

/* A drag of a drawer's edge as the browser sends it: a press, the pointer at
   each of these heights, the release and a move after it. `edge` gives the edge
   as it is drawn at that time. */
let drag_edge = (edge: unit => H.t, ys: list(float)): unit => {
  let number = n => js(Js_of_ocaml.Js.float(n));
  let nothing = js(Js_of_ocaml.Js.wrap_callback(_ => ()));
  /* a drawer of 15 rows, each 10px high without the page's specimen */
  let box =
    js(
      Js_of_ocaml.Js.Unsafe.obj([|
        ("top", number(0.)),
        ("bottom", number(150.)),
      |]),
    );
  let wrapper =
    js(
      Js_of_ocaml.Js.Unsafe.obj([|
        (
          "getBoundingClientRect",
          js(Js_of_ocaml.Js.wrap_callback(() => box)),
        ),
      |]),
    );
  let element =
    js(
      Js_of_ocaml.Js.Unsafe.obj([|
        ("closest", js(Js_of_ocaml.Js.wrap_callback(_ => wrapper))),
        ("setPointerCapture", nothing),
      |]),
    );
  let fire = (event, ~buttons, y) =>
    H.trigger(
      edge(),
      ~event_name=event,
      ~extra_fields=[
        ("currentTarget", element),
        ("clientY", number(y)),
        ("buttons", js(buttons)),
        ("pointerId", js(1)),
        ("preventDefault", nothing),
        ("stopPropagation", nothing),
      ],
    );
  fire("onpointerdown", ~buttons=1, 150.);
  List.iter(ys, ~f=fire("onpointermove", ~buttons=1));
  fire("onpointerup", ~buttons=0, 0.);
  fire("onpointermove", ~buttons=0, 20.);
};

/* A projector as the page draws it. */
let projector_node =
    (
      ~editor_active=true,
      ~inject: Action.t => Ui_effect.t(unit),
      p: Piece.projector,
      info: ProjectorBase.info,
    )
    : H.t => {
  let (node, _) =
    Web.ProjectorView.split_views(
      inject,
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
        p,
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
          read_only: false,
        },
        statics_map: Statics.Map.empty,
        dynamics_map: Dynamics.Map.empty,
        sample_focus: Sample.Focus.init,
        elaborated: None,
      },
      [info.id],
    );
  H.unsafe_convert_exn(node);
};

/* A probe without information displays its empty state inline. */
let absent = () => {
  let entry = model_of("table");
  let info = probe([table(1)]);
  List.iter(
    [
      {
        ...info,
        dynamics: None,
      },
      {
        ...info,
        statics: None,
      },
    ],
    ~f=missing => {
      check(
        bool,
        "no drawer node",
        true,
        Option.is_none(view(missing, entry).below),
      );
      check(int, "no empty row", 0, drawer_rows(missing, entry));
    },
  );
};

let inline_pin = () => {
  let pin = probe([G.int(1)]);
  let inline =
    ProbeProj.tail_model
    |> Sexplib.Sexp.of_string
    |> ProbeProj.M.model_of_sexp
    |> update(pin, ToggleDrawerMode);
  (pin, inline);
};

/* A pin hides the samples of other calls, also the one clicked before. The
   drawer draws the pinned call's table and has exactly the rows for it. */
let pinned_table = () =>
  List.iter(
    [(2, 9), (9, 2)],
    ~f=((clicked, pinned)) => {
      let info = probe(~focus=0, ~pin=1, [table(clicked), table(pinned)]);
      let model = model_of("table");
      in_window(
        Single,
        () => {
          let header_and_rows = pinned + 1;
          check(
            int,
            "drawn",
            header_and_rows,
            count(drawer(info, model), "tr"),
          );
          check(int, "reserved", header_and_rows, drawer_rows(info, model));
        },
      );
    },
  );

let tests = (
  "ProbeDrawer",
  [
    test_case("an absent drawer reserves no space", `Quick, absent),
    test_case(
      "the pinned call's table, in the rows for it",
      `Quick,
      pinned_table,
    ),
    test_case(
      "a card in a probe clears the next line",
      `Quick,
      auto_card(Single, [card]),
    ),
    test_case(
      "a card beside a focused number clears the next line",
      `Quick,
      auto_card(Many, [G.int(1), card]),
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
                probe(
                  ~focus,
                  [
                    G.list_lit(
                      ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
                      [],
                    ),
                    table(1),
                  ],
                ),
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
        let dragged = model |> update(info, SetDrawerRows(25));
        check(int, "dragged taller", 25, drawer_rows(info, dragged));
        let shrunk = model |> update(info, SetDrawerRows(8));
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
      "P pins the call a sample is of, or came from",
      `Quick,
      () => {
        let samples =
          (probe([table(1)]).dynamics |> Option.value_exn).samples;
        let sample = List.hd_exn(samples);
        let pins = (~frame=None, call_stack, expected) =>
          check(
            bool,
            "what P pins",
            true,
            Option.equal(
              Poly.equal,
              expected,
              ProbeProj.pin({
                ...sample,
                call_stack,
                frame,
              }),
            ),
          );
        let (inner, outer) = (frame("inner"), frame("outer"));
        pins(
          [inner, outer],
          Some(SampleFocus(TogglePin([inner.id, outer.id]))),
        );
        pins(
          ~frame=Some(inner),
          [outer],
          Some(Probe(Pin([inner.id, outer.id]))),
        );
        pins([], None);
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
          | [SampleFocus(Capture(capture))] =>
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
        let folded = same("folded", [SetFold(root_list, false)]);
        check(
          int,
          "folded: one summary",
          1,
          count(outline(folded), ".summary"),
        );
        let narrow = same("narrower", [SetDrawerWidth(30)]);
        check(
          bool,
          "narrower: differs",
          false,
          String.equal(html(initial), html(narrow)),
        );
        let taller = same("dragged taller", [SetDrawerRows(25)]);
        check(
          bool,
          "taller: more rows",
          true,
          rows(taller) > rows(initial),
        );
        let shorter = same("dragged shorter", [SetDrawerRows(5)]);
        check(bool, "shorter: within", true, rows(shorter) <= 5);
        /* opened by hand it passes the cap: whole, and the drawer scrolls,
           with the focus on it; else a preview, which doesn't */
        let opened =
          same(
            "opened by hand",
            [
              SetDrawerRows(5),
              SetFold(root_list, true),
              ShowItems(root_list, 20),
            ],
          );
        let focused = probe(~focus=1, [table(1), tall_text(20)]);
        let shows = (msg, info, ~scrolls, ~rows) => {
          let drawer = in_window(Many, () => drawer(info, opened));
          let text =
            H.select_first_exn(
              drawer,
              ~selector=".sample[data-sample-id=\"1\"]",
            );
          check(
            int,
            msg ++ ": the cap",
            5,
            in_window(Many, () => drawer_rows(info, opened)),
          );
          check(
            int,
            msg ++ ": scrolls",
            scrolls,
            count(drawer, ".overflowing"),
          );
          check(int, msg ++ ": rows", rows, count(text, ".fold-row"));
          H.select(text, ~selector=".rows-left-out")
          |> List.map(~f=H.inner_text);
        };
        check(
          list(string),
          "nothing left out of the focused text",
          [],
          shows("focused", focused, ~scrolls=1, ~rows=22),
        );
        check(
          list(string),
          "a preview says what it leaves out",
          ["+18 rows"],
          shows("preview", info, ~scrolls=0, ~rows=5),
        );
      },
    ),
    test_case(
      "in Many mode text is whole in the focused sample alone",
      `Quick,
      () => {
        let rows_of = values => {
          let info = probe(values);
          let model =
            model_of("drawer")
            |> update(info, SetFold(root_list, true))
            |> update(info, ShowItems(root_list, 1000));
          in_window(Many, () => drawer(info, model))
          |> H.select(~selector=".sample")
          |> List.map(~f=count(_, ".fold-row"));
        };
        let cap = ProbeProj.DrawerHeight.max_rows;
        let of_items = n => rows_of(List.init(30, ~f=_ => tall_text(n)));
        let expected = live => [live, ...List.init(29, ~f=_ => cap)];
        check(list(int), "30 of 100 items", expected(102), of_items(100));
        check(list(int), "30 of 400 items", expected(402), of_items(400));
        /* a leaf, whose code has no rows of its own to count */
        let code =
          G.string(
            String.concat(~sep="\n", List.init(100, ~f=Int.to_string)),
          );
        check(
          list(int),
          "a long string: its row, its lines, what is left out",
          [1, cap + 1],
          rows_of([code, code]),
        );
      },
    ),
    test_case(
      "a fold keeps its element when a press on it makes a preview whole",
      `Quick,
      () => {
        /* the tag and classes of each element around the first item */
        let around = focus => {
          let info = probe(~focus, [tall_text(20), tall_text(20)]);
          let model =
            model_of("drawer")
            |> update(info, SetFold(root_list, true))
            |> update(info, ShowItems(root_list, 20));
          let text =
            in_window(Many, () => drawer(info, model))
            |> H.select_first_exn(
                 ~selector=".sample[data-sample-id=\"1\"] .code-text",
               );
          let rec first = (node: H.t): list(string) =>
            switch (node) {
            | Element({ tag_name, children, _ }) => [
                tag_name
                ++ "."
                ++ (attribute(node, "class") |> Option.value(~default="")),
                ...Option.value_map(
                     List.hd(children),
                     ~default=[],
                     ~f=first,
                   ),
              ]
            | Text(_)
            | Widget => []
            };
          (count(text, ".rows-left-out"), first(text));
        };
        let (cut, preview) = around(0);
        let (none, whole) = around(1);
        check(
          pair(int, int),
          "a preview, then whole",
          (1, 0),
          (cut, none),
        );
        check(list(string), "the elements", whole, preview);
      },
    ),
    test_case(
      "Enter and Space on a fold do what a click on it does",
      `Quick,
      () => {
        let values = [tall_text(20), tall_text(20)];
        let info = probe(~focus=0, values);
        let model =
          model_of("drawer")
          |> update(info, ShowItems(root_list, 20))
          |> update(info, SetFold(root_list, false));
        let nothing = js(Js_of_ocaml.Js.wrap_callback(_ => ()));
        /* the head that a query finds in the sample, once drawn anew */
        let successor = js(Js_of_ocaml.Js.Unsafe.obj([||]));
        let asked = ref("");
        let chip =
          js(
            Js_of_ocaml.Js.Unsafe.obj([|
              (
                "querySelector",
                js(
                  Js_of_ocaml.Js.wrap_callback(sel => {
                    asked := Js_of_ocaml.Js.to_string(sel);
                    successor;
                  }),
                ),
              ),
            |]),
          );
        /* only the sample around the head is on the page */
        let element =
          js(
            Js_of_ocaml.Js.Unsafe.obj([|
              (
                "closest",
                js(
                  Js_of_ocaml.Js.wrap_callback(sel =>
                    String.equal(Js_of_ocaml.Js.to_string(sel), ".value")
                      ? chip : js(Js_of_ocaml.Js.null)
                  ),
                ),
              ),
            |]),
          );
        /* what these events on the second sample's fold do, in order */
        let does = events => {
          let done_ = ref([]);
          let add = a => Ui_effect.of_thunk(() => done_ := [a, ...done_^]);
          let local = a =>
            add(
              `Local(
                ProbeProj.action_of_sexp(ProbeProj.M.sexp_of_action(a)),
              ),
            );
          let parent = (a: ProjectorBase.external_action) =>
            switch (a) {
            | SampleFocus(a) => add(`Focus(a))
            | _ => Ui_effect.Ignore /* the view's own, as it is drawn */
            };
          let sample =
            view(
              ~local,
              ~parent,
              ~indication=Some(Util.Direction.Left),
              info,
              model,
            ).
              below
            |> Option.value_exn
            |> H.unsafe_convert_exn
            |> H.select_first_exn(~selector=".sample[data-sample-id=\"1\"]");
          List.iter(events, ~f=((selector, event_name, key)) =>
            H.trigger(
              H.select_first_exn(sample, ~selector),
              ~event_name,
              ~extra_fields=
                no_modifiers
                @ [
                  ("key", js(Js_of_ocaml.Js.string(key))),
                  ("code", js(Js_of_ocaml.Js.string(""))),
                  ("button", js(0)),
                  ("currentTarget", element),
                  ("preventDefault", nothing),
                  ("stopPropagation", nothing),
                ],
            )
          );
          List.rev(done_^);
        };
        let fold = ".fold-head[tabindex=\"0\"]";
        in_window(
          Many,
          () => {
            let click =
              does([
                (".value", "onpointerdown", ""),
                (fold, "onclick", ""),
              ]);
            /* the sample is selected, then the fold opens */
            switch (click) {
            | [
                `Focus(Capture(_) as capture),
                `Local(SetFold(key, true) as open_),
              ]
                when ValueOutline.equal_path(key, root_list) =>
              let z =
                SampleFocusPerform.go(
                  program(
                    ~focus=dynamics_of(info).shown.focus,
                    read(model),
                  ),
                  capture,
                );
              let after = {
                ...info,
                dynamics: {
                  let { samples, _ }: Dynamics.Info.t = dynamics_of(info);
                  let shown =
                    Shown.of_run(
                      z.refractors.sample_focus,
                      Id.Map.singleton(info.id, samples),
                    );
                  Shown.line(info.id, shown)
                  |> Option.map(~f=(line): Dynamics.Info.t =>
                       {
                         samples,
                         line,
                         shown,
                       }
                     );
                },
              };
              let drawn = drawer(after, update(info, open_, model));
              check(
                list(string),
                "the other is the preview",
                ["0"],
                sample_ids(drawn, ".sample")
                |> List.filter(~f=id =>
                     count(
                       drawn,
                       sprintf(
                         ".sample[data-sample-id=\"%s\"] .rows-left-out",
                         id,
                       ),
                     )
                     > 0
                   ),
              );
            | _ => fail("expected a selection, then an open fold")
            };
            List.iter(
              ["Enter", " "],
              ~f=key => {
                FocusEffect.scheduled := None;
                check(
                  bool,
                  "the same as a click: " ++ key,
                  true,
                  Poly.equal(does([(fold, "onkeydown", key)]), click),
                );
                /* and the focus goes to the fold as it is drawn next */
                switch (FocusEffect.scheduled^) {
                | Some(Found(find)) =>
                  check(
                    bool,
                    "the focus stays",
                    true,
                    Option.exists(find(), ~f=el =>
                      phys_equal(js(el), successor)
                    ),
                  );
                  check(
                    string,
                    "on this fold",
                    sprintf(
                      ".fold-head:not(.more)[data-fold-head=\"%s\"]",
                      ValueOutlineView.path_attr(root_list),
                    ),
                    asked^,
                  );
                | _ => fail("expected the focus to stay on the fold")
                };
                FocusEffect.scheduled := None;
              },
            );
            check(
              int,
              "Tab does nothing",
              0,
              List.length(does([(fold, "onkeydown", "Tab")])),
            );
          },
        );
      },
    ),
    test_case(
      "an empty line of a string has its row in a preview",
      `Quick,
      () => {
        let text = G.string("a\n\n" ++ String.make(30, '\n') ++ "b");
        let texts =
          in_window(Many, () =>
            drawer(probe([G.int(1), text]), model_of("drawer"))
          )
          |> H.select(~selector=".fold-pretty .fold-row")
          |> List.map(~f=H.inner_text);
        let cap = ProbeProj.DrawerHeight.max_rows;
        check(int, "its rows", cap - 1, List.length(texts));
        check(
          bool,
          "none is empty",
          false,
          List.mem(texts, "", ~equal=String.equal),
        );
      },
    ),
    test_case(
      "the moves of one press on the drawer's edge name one drag",
      `Quick,
      () => {
        /* what each change set, and the drag it was part of */
        let changes = ref([]);
        let local = action => {
          switch (
            ProbeProj.action_of_sexp(ProbeProj.M.sexp_of_action(action))
          ) {
          | SetDrawerRows(rows) =>
            changes := [(rows, DragStep.current^), ...changes^]
          | _ => () /* this lists one action, whatever others there are */
          };
          Ui_effect.Ignore;
        };
        let edge =
          view(~local, probe([tall_text(20)]), model_of("drawer")).below
          |> Option.value_exn
          |> H.unsafe_convert_exn
          |> H.select_first_exn(~selector=".drawer-edge");
        let drag = ys => {
          changes := [];
          drag_edge(() => edge, ys);
          let (rows, drags) = List.unzip(List.rev(changes^));
          (rows, List.dedup_and_sort(drags, ~compare=Poly.compare));
        };
        let (rows, first) = drag([151., 120., 90.]);
        check(
          list(int),
          "a size for each move of a row or more",
          [12, 9],
          rows,
        );
        let (_, second) = drag([120.]);
        check(
          pair(int, int),
          "one name for each",
          (1, 1),
          (List.length(first), List.length(second)),
        );
        check(
          bool,
          "each its own",
          true,
          !Poly.equal(first, second)
          && List.for_all(first @ second, ~f=Option.is_some),
        );
        check(
          bool,
          "and none once released",
          true,
          Option.is_none(DragStep.current^),
        );
      },
    ),
    test_case(
      "the drawer reserves the rows of what it draws",
      `Quick,
      () => {
        let hand = n =>
          G.list_lit(
            ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
            List.init(n, ~f=_ => card),
          );
        let text = {
          ...read(model_of("drawer")),
          rich_off: true,
        };
        let always = {
          ...read(model_of("drawer")),
          auto_rich: true,
        };
        let check_drawer = (name, ~views, ~texts, ~rows, model, values) => {
          let model =
            ProbeProj.M.model_of_sexp(ProbeProj.sexp_of_probe_model(model));
          let info = probe(values);
          let node = drawer(info, model);
          check(int, name ++ ": views", views, count(node, ".value-rich"));
          check(int, name ++ ": texts", texts, count(node, ".fold-outline"));
          check(int, name ++ ": rows", rows, drawer_rows(info, model));
          check(
            option(int),
            name ++ ": the height drawn",
            Some(rows),
            view(info, model).below_rows,
          );
        };
        let plain = read(model_of("drawer"));
        check_drawer("a card", ~views=1, ~texts=0, ~rows=4, plain, [card]);
        check_drawer(
          "a hand",
          ~views=1,
          ~texts=0,
          ~rows=4,
          plain,
          [hand(10)],
        );
        check_drawer(
          "a hand as text",
          ~views=0,
          ~texts=1,
          ~rows=12,
          text,
          [hand(10)],
        );
        check_drawer(
          "a number",
          ~views=0,
          ~texts=1,
          ~rows=1,
          plain,
          [G.int(1)],
        );
        check_drawer(
          "a card in a well",
          ~views=1,
          ~texts=0,
          ~rows=4,
          always,
          [card],
        );
        check_drawer(
          "text in a well",
          ~views=0,
          ~texts=1,
          ~rows=12,
          {
            ...always,
            rich_off: true,
          },
          [hand(10)],
        );
      },
    ),
    test_case(
      "Shift+Right resizes only an outline that is drawn",
      `Quick,
      () => {
        let picked =
          model_of("card") |> update(probe([card]), SetDrawerMode(true));
        let text = model_of("drawer");
        check(int, "a card by itself", 0, resizes(probe([card]), text));
        check(int, "a card picked", 0, resizes(probe([card]), picked));
        in_window(
          Many,
          () => {
            let mixed = focus => probe(~focus, [card, tall_text(10)]);
            check(int, "a card beside text", 0, resizes(mixed(0), text));
            check(int, "the text", 1, resizes(mixed(1), text));
            check(
              int,
              "the text, a card picked",
              1,
              resizes(mixed(1), picked),
            );
          },
        );
        let hidden = probe(~pin=5, [tall_text(10)]);
        check(int, "no sample shown", 0, resizes(hidden, text));
      },
    ),
    test_case(
      "the rows reserved in the code follow the drawer drawn",
      `Quick,
      () => {
        /* ten cards, which are four rows as cards and twelve as text; then a
           number */
        let hand =
          G.list_lit(
            ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
            List.init(10, ~f=_ => card),
          );
        let info = probe([hand, G.int(42)]);
        let dynamics = dynamics_of(info);
        let statics = Id.Map.singleton(info.id, statics);
        let samples = Id.Map.singleton(info.id, dynamics.samples);
        let first = dynamics.shown.focus;
        let second =
          dynamics_of(probe(~focus=1, [hand, G.int(42)])).shown.focus;
        let open_ = read(model_of("drawer"));
        let calculate = (z, syntax) =>
          CachedSyntax.calculate(
            ~show_implicit_quantifiers=false,
            z,
            statics,
            samples,
            syntax,
          );
        in_window(
          Single,
          () => {
            let z = program(~focus=first, open_);
            let syntax =
              CachedSyntax.mk(
                ~show_implicit_quantifiers=false,
                ~info_map=statics,
                ~dyn_map=samples,
                z,
              );
            check(int, "cards", 4, reserved(syntax));
            /* a key that changes nothing here: the focus made anew, equal */
            let same =
              calculate(
                {
                  ...z,
                  refractors: {
                    ...z.refractors,
                    sample_focus: {
                      ...first,
                      index: first.index,
                    },
                  },
                },
                syntax,
              );
            check(bool, "nothing to do", true, phys_equal(same, syntax));
            /* the editor goes through its probes at each action */
            let editor = (state: Editor.t) =>
              Editor.Update.calculate(
                ~settings=CoreSettings.on,
                ~autoprobe_mode=Off,
                ~is_edited=false,
                ~run=Unsettled,
                {
                  ...CachedStatics.empty,
                  info_map: statics,
                },
                samples,
                state,
              );
            let once = editor(Editor.Model.mk(z, ~root=Exp));
            let twice = editor(once);
            check(int, "in the editor", 4, reserved(once.syntax));
            check(
              bool,
              "no work for a key that changes nothing",
              true,
              phys_equal(once.syntax, twice.syntax),
            );
            let moved = {
              ...z,
              refractors: {
                ...z.refractors,
                sample_focus: second,
              },
            };
            /* and it is selected at once */
            let selected =
              calculate(
                Zipper.select(Left, moved) |> Option.value_exn,
                syntax,
              );
            check(int, "the focus moves", 1, reserved(selected));
            check(
              list(string),
              "with a selection",
              [Id.to_string(info.id)],
              List.map(selected.selection_ids, ~f=Id.to_string),
            );
            let syntax = calculate(moved, syntax);
            check(int, "the focus moves to the number", 1, reserved(syntax));
            let syntax = calculate(z, syntax);
            check(int, "and back", 4, reserved(syntax));
            ProbeProj.Settings.go(ToggleAutoRichDefault);
            let syntax = calculate(z, syntax);
            check(int, "rich views off", 12, reserved(syntax));
            ProbeProj.Settings.go(SetWindow(Many));
            let syntax = calculate(moved, syntax);
            check(int, "Many: the tallest", 12, reserved(syntax));
            let pinned = {
              ...z,
              refractors: {
                ...z.refractors,
                sample_focus: {
                  ...second,
                  pinned: Some(second.calls),
                },
              },
            };
            let syntax = calculate(pinned, syntax);
            check(int, "a pin hides the cards", 1, reserved(syntax));
          },
        );
      },
    ),
    test_case(
      "the rows reserved follow which samples Many shows",
      `Quick,
      () => {
        /* more than it has room for, the last one tall */
        let values =
          List.init(35, ~f=i => i == 34 ? tall_text(10) : G.int(1));
        let at = focus => {
          let info = probe(~focus, values);
          let model = model_of("drawer");
          (
            program(~focus=dynamics_of(info).shown.focus, read(model)),
            () => drawer_rows(info, model),
          );
        };
        let samples =
          Id.Map.singleton(
            Id.mk_str("probe"),
            dynamics_of(probe(values)).samples,
          );
        let statics = Id.Map.singleton(Id.mk_str("probe"), statics);
        let (early, drawn_early) = at(5);
        let (late, drawn_late) = at(34);
        in_window(
          Many,
          () => {
            let before =
              CachedSyntax.mk(
                ~show_implicit_quantifiers=false,
                ~info_map=statics,
                ~dyn_map=samples,
                early,
              );
            check(int, "without the tall one", 1, reserved(before));
            check(int, "as drawn", drawn_early(), reserved(before));
            let moved =
              CachedSyntax.calculate(
                ~show_implicit_quantifiers=false,
                late,
                statics,
                samples,
                before,
              );
            check(int, "with it", 12, reserved(moved));
            check(int, "as drawn", drawn_late(), reserved(moved));
            /* undo: the editor from before, whose focus is still in view */
            let undone =
              CachedSyntax.calculate(
                ~show_implicit_quantifiers=false,
                early,
                statics,
                samples,
                before,
              );
            check(int, "undone, as drawn", drawn_early(), reserved(undone));
          },
        );
      },
    ),
    test_case(
      "no rows are reserved where no drawer is drawn",
      `Quick,
      () => {
        let info = probe([tall_text(3)]);
        let check_drawer = (msg, drawn, info: ProjectorBase.info) => {
          let view = view(info, model_of("drawer"));
          check(bool, msg, drawn, Option.is_some(view.below));
          check(bool, "rows", drawn, Option.is_some(view.below_rows));
          check(
            bool,
            "reserved",
            drawn,
            drawer_rows(info, model_of("drawer")) > 0,
          );
        };
        check_drawer("evaluated", true, info);
        check_drawer(
          "not evaluated",
          false,
          {
            ...info,
            dynamics: None,
          },
        );
        check_drawer(
          "without statics",
          false,
          {
            ...info,
            statics: None,
          },
        );
      },
    ),
    test_case(
      "what the keys and the focus cost",
      `Quick,
      () => {
        let id = Id.mk_str("probe");
        let info = probe([G.int(1), tall_text(3)]);
        let samples = Id.Map.singleton(id, dynamics_of(info).samples);
        let focus = n =>
          dynamics_of(probe(~focus=n, [G.int(1), tall_text(3)])).shown.
            focus;
        let statics = {
          ...CachedStatics.empty,
          info_map: Id.Map.singleton(id, statics),
        };
        let calculate = (~is_edited=false, editor) =>
          Editor.Update.calculate(
            ~settings=CoreSettings.on,
            ~autoprobe_mode=Off,
            ~is_edited,
            ~run=Unsettled,
            statics,
            samples,
            editor,
          );
        let act = (a: Action.t, editor) =>
          switch (
            Editor.Update.update(
              ~settings=CoreSettings.on,
              a,
              statics,
              samples,
              editor,
            )
          ) {
          | Ok(editor) => calculate(~is_edited=Action.is_edit(a), editor)
          | Error(_) => fail("the action failed")
          };
        let move_focus = (n, editor: Editor.t) =>
          calculate({
            ...editor,
            state: {
              ...editor.state,
              zipper: {
                ...editor.state.zipper,
                refractors: {
                  ...editor.state.zipper.refractors,
                  sample_focus: focus(n),
                },
              },
            },
          });
        /* how many of these find the cache anew, which makes a new one */
        let cost = (editor, steps) =>
          List.fold(
            steps,
            ~init=(0, editor),
            ~f=((n, editor: Editor.t), step) => {
              let after: Editor.t = step(editor);
              (phys_equal(editor.syntax, after.syntax) ? n : n + 1, after);
            },
          )
          |> fst;
        let key = d => act(Move(Local(d, ByChar)));
        let keys = [key(Left), key(Right), key(Left), key(Right)];
        let slash = (b, editor) => {
          ProbeProj.Settings.set_sticky(b);
          calculate(editor);
        };
        let moves = [move_focus(1), move_focus(0), move_focus(1)];
        let editor = model =>
          calculate(
            Editor.Model.mk(program(~focus=focus(0), model), ~root=Exp),
          );
        in_window(
          Single,
          () => {
            let closed = editor(read(plain));
            check(int, "arrow keys", 0, cost(closed, keys));
            check(int, "the focus, none open", 0, cost(closed, moves));
            check(
              int,
              "a menu's keys, none open",
              0,
              cost(closed, [slash(true), slash(false)]),
            );
            check(int, "an edit", 1, cost(closed, [act(Insert("2"))]));
            let opened = editor(read(model_of("drawer")));
            check(int, "arrow keys, one open", 0, cost(opened, keys));
            check(int, "the focus, one open", 3, cost(opened, moves));
          },
        );
      },
    ),
    test_case(
      "the room for a projector follows its model",
      `Quick,
      () => {
        let z = Parser.to_zipper("^^fold(1)", ~root=Exp) |> Option.value_exn;
        let editor = Editor.Model.mk(z, ~root=Exp);
        let width = (editor: Editor.t) =>
          switch (Id.Map.to_alist(editor.syntax.shape_map)) {
          | [(_, shape)] => shape.horizontal
          | _ => fail("expected one projector")
          };
        let model = "((text abcdef)(expanded false)(always_render false))";
        let set =
          Editor.Update.update(
            ~settings=CoreSettings.on,
            Project(SetModel(0, Fold, model, None)),
            CachedStatics.empty,
            Id.Map.empty,
            editor,
          );
        switch (set) {
        | Error(_) => fail("the action failed")
        | Ok(editor') =>
          let editor' =
            Editor.Update.calculate(
              ~settings=CoreSettings.on,
              ~autoprobe_mode=Off,
              ~is_edited=false,
              ~run=Unsettled,
              CachedStatics.empty,
              Id.Map.empty,
              editor',
            );
          check(
            pair(int, int),
            "as wide as its text",
            (1, 6),
            (width(editor), width(editor')),
          );
        };
      },
    ),
    test_case(
      "Shift+Esc resets the probe and the focus at once",
      `Quick,
      () => {
        let info = probe([table(1)]);
        let model =
          model_of("drawer")
          |> update(
               info,
               SetFold(
                 {
                   up: [
                     {
                       through: List,
                       name: None,
                       nth: 0,
                     },
                   ],
                   part: None,
                 },
                 true,
               ),
             );
        let (actions, others) = shift_key("Escape", info, model);
        check(int, "nothing by itself", 0, List.length(actions));
        check(
          list(string),
          "one change",
          [
            model_of("drawer") |> ProbeProj.M.sexp_of_model |> Sexp.to_string,
          ],
          List.map(
            others,
            ~f=
              fun
              | ResetModel(model) => model
              | _ => "another action",
          ),
        );
      },
    ),
    test_case(
      "a sample that a pin hides has no say in the drawer",
      `Quick,
      () => {
        let info = probe(~pin=1, [table(20), table(2)]);
        List.iter([Sample.Window.Single, Many], ~f=window =>
          in_window(
            window,
            () => {
              let mode = Sample.Window.show_mode(window);
              let tables = drawer(info, model_of("table"));
              check(int, mode ++ ": its rows", 2, count(tables, "tbody tr"));
              check(
                int,
                mode ++ ": the drawer's",
                3,
                drawer_rows(info, model_of("table")),
              );
              let own = {
                ...read(model_of("drawer")),
                sample_widths: [(1, 40)],
              };
              let own =
                ProbeProj.M.model_of_sexp(
                  ProbeProj.sexp_of_probe_model(own),
                );
              check(
                bool,
                mode ++ ": the keys resize the one shown",
                true,
                Poly.equal(
                  fst(shift_key("ArrowRight", info, own)),
                  [ProbeProj.SetSampleWidth(1, Some(44))],
                ),
              );
            },
          )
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
        let marked = (~editor_active) =>
          projector_node(
            ~editor_active,
            ~inject=_ => Ui_effect.Ignore,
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
          )
          |> H.has_class(~cls="has-open-menu");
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
    test_case(
      "a deferred edit with unchanged probe sources reuses probe_rows",
      `Quick,
      () => {
        let id = Id.mk_str("probe");
        let info = probe([tall_text(10), G.int(1)]);
        let dyn_map = Id.Map.singleton(id, dynamics_of(info).samples);
        let info_map = Id.Map.singleton(id, Option.value_exn(info.statics));
        let focus0 = dynamics_of(info).shown.focus;
        let open_model = {
          ...ProbeProj.init_probe_model,
          drawer_mode: true,
        };
        let z0 = program(~focus=focus0, open_model);
        let syntax0 =
          CachedSyntax.init(z0)
          |> CachedSyntax.calculate(
               ~show_implicit_quantifiers=false,
               z0,
               info_map,
               dyn_map,
               ~elaborated=None,
             );
        let rows0 = reserved(syntax0);
        check(bool, "drawer is open", true, rows0 > 1);
        /* Marking syntax old (an edit while statics/dynamics are deferred)
           with the same probe sources must reuse probe_rows directly. */
        let syntax1 =
          CachedSyntax.mark_old(syntax0)
          |> CachedSyntax.calculate(
               ~show_implicit_quantifiers=false,
               z0,
               info_map,
               dyn_map,
               ~elaborated=None,
             );
        check(
          bool,
          "reuses probe_rows map",
          true,
          phys_equal(syntax1.probe_rows, syntax0.probe_rows),
        );
        /* When a source DOES change alongside an edit (e.g. focus moves to
           the shorter sample), probe_rows must recompute. */
        let info1 = probe(~focus=1, [tall_text(10), G.int(1)]);
        let z1 = program(~focus=dynamics_of(info1).shown.focus, open_model);
        let syntax2 =
          CachedSyntax.mark_old(syntax1)
          |> CachedSyntax.calculate(
               ~show_implicit_quantifiers=false,
               z1,
               info_map,
               dyn_map,
               ~elaborated=None,
             );
        check(int, "recomputes on focus change", 1, reserved(syntax2));
        /* Closing the drawer alongside an edit also recomputes. */
        let z2 = program(~focus=focus0, ProbeProj.init_probe_model);
        let syntax3 =
          CachedSyntax.mark_old(syntax0)
          |> CachedSyntax.calculate(
               ~show_implicit_quantifiers=false,
               z2,
               info_map,
               dyn_map,
               ~elaborated=None,
             );
        check(int, "recomputes on model change", 0, reserved(syntax3));
      },
    ),
    test_case(
      "CardRenderer.parse memoizes by value and handles non-card lists",
      `Quick,
      () => {
        let hand =
          G.list_lit(
            ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
            [card, card],
          );
        switch (
          CardRenderer.parse(Sort.Exp, hand),
          CardRenderer.parse(Sort.Exp, hand),
        ) {
        | (Some(v1), Some(v2)) =>
          check(
            bool,
            "memoized parse returns the same Hand",
            true,
            phys_equal(v1, v2),
          )
        | _ => fail("expected a valid card hand")
        };
        let non_cards =
          G.list_lit(
            ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
            List.init(200, ~f=G.int),
          );
        check(
          bool,
          "non-card list is None",
          true,
          Option.is_none(CardRenderer.parse(Sort.Exp, non_cards)),
        );
        let mixed =
          G.list_lit(
            ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
            [card, G.int(1)],
          );
        check(
          bool,
          "mixed list is None",
          true,
          Option.is_none(CardRenderer.parse(Sort.Exp, mixed)),
        );
        let empty =
          G.list_lit(~ty=IdTagged.FreshGrammar.Typ.unknown(Internal), []);
        check(
          bool,
          "empty list parses as empty hand",
          true,
          Option.is_some(CardRenderer.parse(Sort.Exp, empty)),
        );
      },
    ),
    test_case(
      "auto-rich checks skip drawer-only renderers",
      `Quick,
      () => {
        module T = IdTagged.FreshGrammar.Typ;
        let ascribed_table = rows =>
          G.list_lit(
            ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
            List.init(rows, ~f=n =>
              G.asc(
                G.tuple_entries([G.labeled("x", G.int(n))]),
                T.prod_entries([T.labeled("x", T.int())]),
              )
            ),
          );
        let built_during = f => {
          let before = IdTagged.built^;
          f();
          IdTagged.built^ - before;
        };
        let drawer_work = n => {
          let info = probe(List.init(n, ~f=_ => ascribed_table(5)));
          in_window(Single, () =>
            built_during(() =>
              ignore(drawer_rows(info, model_of("drawer")): int)
            )
          );
        };
        let view_work = n => {
          let info = probe(List.init(n, ~f=_ => ascribed_table(5)));
          in_window(Single, () =>
            built_during(() =>
              ignore(view(info, plain): ProjectorBase.View.t)
            )
          );
        };
        /* Warm up ValueOutline's structural cache so only per-sample
           renderer checks differ between 1 and 40 samples. */
        ignore(drawer_work(1): int);
        let d1 = drawer_work(1);
        let d40 = drawer_work(40);
        check(
          int,
          "drawer_rows does not parse unfocused sibling tables",
          d1,
          d40,
        );
        ignore(view_work(1): int);
        let v1 = view_work(1);
        let v40 = view_work(40);
        check(
          int,
          "view auto_rich_ready does not parse unfocused sibling tables",
          v1,
          v40,
        );
      },
    ),
    a_drag_keeps_what_it_drags,
    test_case(
      "an inline pin restored as the program value of 1",
      `Quick,
      () => {
        let (pin, inline) = inline_pin();
        check(
          bool,
          "inline while pinned",
          true,
          Option.is_none(view(pin, inline).below),
        );
        let final = {
          ...pin,
          program_value: true,
        };
        check(
          int,
          "below the program when switched back on",
          1,
          count(drawer(final, inline), ".sample"),
        );
      },
    ),
  ],
);
