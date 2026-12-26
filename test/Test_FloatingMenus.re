/* Menus on a stubbed page: which way a sample's menu opens and what it hangs
   from (FloatingElement), what closes a menu (MenuListener), and the sidebar
   control that sets how many samples a probe shows. */
open Alcotest;
module Js = Js_of_ocaml.Js;
module H = Virtual_dom_test_helpers.Node_helpers;
module Effect = Ui_effect;

open FakePage;

/* --- FloatingElement --- */

/* A 180x200 menu on a sample, given by its left, top, right and bottom, in a
   code box that clips, in a #main spanning 0..1000 by 0..800. */
let make_page: Js.Unsafe.any =
  Js.Unsafe.eval_string(
    {|((left, top, right, bottom, boxBottom) => {
      const el = (parentNode, classes, [left, top, right, bottom], overflow) => {
        const set = new Set(classes);
        return Object.assign(new HTMLElement(), {parentNode, overflow, set,
          classList: {contains: c => set.has(c), add: c => set.add(c), remove: c => set.delete(c)},
          getClientRects: () => ({length: 1}),
          getBoundingClientRect: () => ({left, top, right, bottom})});
      };
      const main = el(null, [], [0, 0, 1000, 800], "auto");
      const box = el(main, [], [0, 0, 1000, boxBottom], "auto");
      const sample = el(box, ["sample"], [left, top, right, bottom], "visible");
      const menu = el(sample, ["sample-context-menu"], [0, 0, 180, 200], "visible");
      const data = {"anchor-class": "sample", "anchor-edge": "bottom",
        "local-top": "0", "local-left": "3", "flip": "true"};
      menu.getAttribute = n => data[n.replace("data-float-", "")] ?? null;
      menu.offsetWidth = 180; menu.offsetHeight = 200;
      menu.style = {setProperty: () => {}, visibility: "hidden", left: "0px", top: "0px"};
      const name = el(main, ["outline-name"], [50, 110, 70, 135], "visible");
      main.querySelector = selector => selector === ".outline-name" ? name : null;
      return {main, menu, data};
    })|},
  );

type placed = {
  visible: bool,
  left: float,
  top: float,
  side: list(string),
};

let place =
    (
      ~displayed=true,
      ~box_bottom=800.,
      ~menu_width=180,
      ~data=[],
      (left, top, right, bottom),
    )
    : placed => {
  let page =
    Js.Unsafe.fun_call(
      make_page,
      Array.map([|left, top, right, bottom, box_bottom|], ~f=x =>
        Js.Unsafe.inject(Js.float(x))
      ),
    );
  let menu = Js.Unsafe.get(page, "menu");
  Js.Unsafe.set(menu, "offsetWidth", menu_width);
  if (!displayed) {
    Js.Unsafe.set(
      menu,
      "getClientRects",
      Js.wrap_callback(() =>
        Js.Unsafe.obj([|("length", Js.Unsafe.inject(0))|])
      ),
    );
  };
  List.iter(data, ~f=((name, value)) =>
    Js.Unsafe.set(
      Js.Unsafe.get(page, "data"),
      Js.string(name),
      value |> Option.map(~f=Js.string) |> Js.Opt.option,
    )
  );
  with_props(
    document(),
    [
      (
        "getElementById",
        Js.Unsafe.inject(
          Js.wrap_callback(id =>
            String.equal(Js.to_string(id), "main")
              ? Js.Unsafe.get(page, "main") : Js.null
          ),
        ),
      ),
      (
        "getElementsByClassName",
        Js.Unsafe.inject(
          Js.wrap_callback(_ =>
            Js.Unsafe.obj([|
              ("length", Js.Unsafe.inject(1)),
              ("item", Js.Unsafe.inject(Js.wrap_callback(_ => menu))),
            |])
          ),
        ),
      ),
    ],
    () =>
    with_props(
      window,
      [
        (
          "getComputedStyle",
          Js.Unsafe.eval_string(
            {|(e => ({overflowX: e.overflow, overflowY: e.overflow}))|},
          ),
        ),
      ],
      () => {
        Util.FloatingElement.update_all();
        layout();
      },
    )
  );
  let style = name =>
    Js.to_string(Js.Unsafe.get(Js.Unsafe.get(menu, "style"), name));
  let px = name =>
    style(name) |> String.chop_suffix_exn(~suffix="px") |> Float.of_string;
  {
    visible: String.equal(style("visibility"), "visible"),
    left: px("left"),
    top: px("top"),
    side:
      List.filter(
        [
          "open-down-right",
          "open-down-left",
          "open-up-right",
          "open-up-left",
        ],
        ~f=c =>
        Js.to_bool(
          Js.Unsafe.meth_call(
            Js.Unsafe.get(menu, "set"),
            "has",
            [|Js.Unsafe.inject(Js.string(c))|],
          ),
        )
      ),
  };
};

let check_place = (msg, ~left, ~top, ~side, placed) => {
  check(bool, msg ++ ": visible", true, placed.visible);
  check(float(0.01), msg ++ ": left", left, placed.left);
  check(float(0.01), msg ++ ": top", top, placed.top);
  check(list(string), msg ++ ": side", [side], placed.side);
};

let floating_tests = [
  test_case("a field can hang from a row outside its ancestors", `Quick, () =>
    place(
      ~data=[
        ("anchor-id", Some("main")),
        ("anchor-class", Some("outline-name")),
        ("anchor-edge", Some("top")),
      ],
      (100., 100., 150., 125.),
    )
    |> check_place("row", ~left=53., ~top=110., ~side="open-down-right")
  ),
  test_case("a menu opens under its sample where there is room", `Quick, () =>
    place((100., 100., 150., 125.))
    |> check_place("room", ~left=103., ~top=125., ~side="open-down-right")
  ),
  test_case("a menu flips above a sample near the bottom", `Quick, () =>
    place((100., 700., 150., 725.))
    |> check_place("bottom", ~left=103., ~top=500., ~side="open-up-right")
  ),
  test_case(
    "a menu lines up with the right of a sample near the right edge",
    `Quick,
    () => {
      place((900., 100., 950., 125.))
      |> check_place("right", ~left=767., ~top=125., ~side="open-down-left");
      place((900., 700., 950., 725.))
      |> check_place("corner", ~left=767., ~top=500., ~side="open-up-left");
    },
  ),
  test_case(
    "a menu too wide for either side starts at the pane's left edge",
    `Quick,
    () =>
    place(~menu_width=979, (880., 100., 950., 125.))
    |> check_place("wide", ~left=0., ~top=125., ~side="open-down-left")
  ),
  test_case(
    "a menu at the caret opens below its line, or above it near the bottom",
    `Quick,
    () => {
      /* the caret in code that starts at 100,100, on a line 25 tall */
      let at_caret = (~x, ~y) =>
        place(
          ~data=[
            ("anchor-edge", None),
            ("local-left", Some(Float.to_string(x))),
            ("local-top", Some(Float.to_string(y))),
            ("local-height", Some("25.")),
          ],
          (100., 100., 950., 790.),
        );
      at_caret(~x=50., ~y=50.)
      |> check_place("top", ~left=150., ~top=175., ~side="open-down-right");
      at_caret(~x=50., ~y=600.)
      |> check_place("bottom", ~left=150., ~top=500., ~side="open-up-right");
      at_caret(~x=800., ~y=600.)
      |> check_place("corner", ~left=720., ~top=500., ~side="open-up-left");
      at_caret(~x=50., ~y=685.)
      |> check_place(
           "a line half out of the pane",
           ~left=150.,
           ~top=585.,
           ~side="open-up-right",
         );
      check(
        bool,
        "a line all out of it",
        false,
        at_caret(~x=50., ~y=710.).visible,
      );
    },
  ),
  test_case(
    "a menu that isn't displayed is left alone",
    `Quick,
    () => {
      let hidden = place(~displayed=false, (100., 100., 150., 125.));
      check(bool, "not shown", false, hidden.visible);
      check(list(string), "opens to no side", [], hidden.side);
    },
  ),
  test_case(
    "a menu hangs from the part of its sample that shows",
    `Quick,
    () => {
      place(~box_bottom=300., (100., 100., 150., 600.))
      |> check_place("cut", ~left=103., ~top=300., ~side="open-down-right");
      check(
        bool,
        "hidden once none of it shows",
        false,
        place(~box_bottom=300., (100., 400., 150., 425.)).visible,
      );
    },
  ),
];

/* --- MenuListener --- */

/* A menu listener with its document, as a fresh page would have. The menu's
   element is "menu"; there are others like it on the page, of the class
   "test-menu". [press] is a click on an element of this id and class, in the
   selected cell unless [cell] has other classes; [closed]
   counts the close effects; [passed] is the keys the listener let through. */
type listener = {
  open_menu: unit => unit,
  press: (~id: string=?, ~cell: string=?, string) => unit,
  key: string => unit,
  wheel: unit => unit,
  remove_menu: unit => unit,
  passed: ref(list(string)),
  closed: ref(int),
  keys: ref(list(string)),
};

module Plain = {
  let supports_keys = true;
  let scroll_into_view = false;
  let close_on_scroll = false;
  let close_on_other_keys = true;
};

let with_listener =
    (
      ~config as module C: Util.MenuListener.Config=(module Plain),
      f: listener => unit,
    )
    : unit => {
  let handlers: ref(list((string, Js.Unsafe.any))) = ref([]);
  let time = ref(0.);
  let present = ref(true);
  /* The listeners go on the document when a menu first syncs. */
  let fire = (name, event) =>
    List.Assoc.find(handlers^, ~equal=String.equal, name)
    |> Option.iter(~f=handler => {
         let _: Js.Unsafe.any =
           Js.Unsafe.fun_call(handler, [|Js.Unsafe.inject(event)|]);
         ();
       });
  let listen = (
    "addEventListener",
    Js.Unsafe.inject(
      Js.wrap_callback((name, handler) =>
        handlers := [(Js.to_string(name), handler), ...handlers^]
      ),
    ),
  );
  let on_page = [
    listen,
    (
      "getElementById",
      Js.Unsafe.inject(
        Js.wrap_callback(id =>
          String.equal(Js.to_string(id), "main")
            ? Js.some(Js.Unsafe.obj([|listen|])) : Js.null
        ),
      ),
    ),
    (
      "querySelector",
      Js.Unsafe.inject(
        Js.wrap_callback(selector =>
          present^
          || !
               String.is_substring(
                 Js.to_string(selector),
                 ~substring="'menu'",
               )
            ? Js.some(Js.Unsafe.obj([||])) : Js.null
        ),
      ),
    ),
  ];
  let clock = Js.Unsafe.inject(Js.wrap_callback(() => Js.float(time^)));
  with_props(document(), on_page, () =>
    with_props(
      Js.Unsafe.get(Js.Unsafe.global, "performance"),
      [("now", clock)],
      () => {
        module Listener =
          Util.MenuListener.Make(Util.MenuListener.MkPage(), C);
        let closed = ref(0);
        let keys = ref([]);
        let passed = ref([]);
        f({
          closed,
          keys,
          passed,
          wheel: () => fire("wheel", Js.Unsafe.obj([||])),
          remove_menu: () => present := false,
          open_menu: () => {
            Listener.sync(
              ~owner="menu",
              ~menu_open=true,
              ~on_close=() => Effect.of_sync_fun(() => incr(closed), ()),
              ~handle_key=
                k =>
                  String.equal(k, "ArrowDown")
                    ? Some(
                        Effect.of_sync_fun(() => keys := [k, ...keys^], ()),
                      )
                    : None,
              (),
            );
            /* past the grace period of the click that opened it */
            time := time^ +. 1000.;
          },
          press: (~id="", ~cell="code-editor selected", cls) =>
            fire(
              "pointerdown",
              Js.Unsafe.fun_call(
                Js.Unsafe.eval_string(
                  {|((id, cls, cell) => {
                    const el = (id, parentNode, classes) => Object.assign(new HTMLElement(),
                      {id, parentNode, classList: {contains: c => classes.split(" ").includes(c)}});
                    return {target: el(id, el("", null, cell), cls)};
                  })|},
                ),
                [|
                  Js.Unsafe.inject(Js.string(id)),
                  Js.Unsafe.inject(Js.string(cls)),
                  Js.Unsafe.inject(Js.string(cell)),
                |],
              ),
            ),
          key: k => {
            let event =
              Js.Unsafe.fun_call(
                Js.Unsafe.eval_string(
                  {|(key => ({key, stopped: false, preventDefault() {}, stopPropagation() {this.stopped = true}}))|},
                ),
                [|Js.Unsafe.inject(Js.string(k))|],
              );
            fire("keydown", event);
            if (!Js.to_bool(Js.Unsafe.get(event, "stopped"))) {
              passed := [k, ...passed^];
            };
          },
        });
      },
    )
  );
};

let listener_tests = [
  test_case("a click outside closes an open menu, once", `Quick, () =>
    with_listener(({ open_menu, press, closed, _ }) => {
      press("code");
      check(int, "nothing open", 0, closed^);
      open_menu();
      press("code");
      press("code");
      check(int, "closed", 1, closed^);
    })
  ),
  test_case(
    "a click in the menu, or on the button that opens it, leaves it",
    `Quick,
    () =>
    with_listener(({ open_menu, press, closed, _ }) => {
      open_menu();
      press(~id="menu", "test-menu");
      press("menu-trigger");
      check(int, "still open", 0, closed^);
      press(~id="other", "test-menu");
      check(int, "a click in another like it", 1, closed^);
    })
  ),
  test_case(
    "a click in another cell closes the menu, also on its button there",
    `Quick,
    () =>
    with_listener(({ open_menu, press, closed, _ }) => {
      open_menu();
      press(~cell="code-editor", "menu-trigger");
      check(int, "on the button", 1, closed^);
      open_menu();
      press(~cell="code-editor", ~id="menu", "test-menu");
      check(int, "on its double", 2, closed^);
    })
  ),
  test_case(
    "a menu that has left the page takes no key, though others like it are there",
    `Quick,
    () =>
    with_listener(({ open_menu, key, keys, passed, remove_menu, _ }) => {
      open_menu();
      key("ArrowDown");
      check(list(string), "there", [], passed^);
      remove_menu();
      key("ArrowDown");
      key("ArrowDown");
      check(list(string), "gone", ["ArrowDown", "ArrowDown"], passed^);
      check(list(string), "nor acts on it", ["ArrowDown"], keys^);
    })
  ),
  test_case("an open menu takes the keys it handles", `Quick, () =>
    with_listener(({ open_menu, key, keys, _ }) => {
      key("ArrowDown");
      check(list(string), "closed: not its key", [], keys^);
      open_menu();
      key("ArrowDown");
      key("x");
      check(list(string), "open", ["ArrowDown"], keys^);
    })
  ),
  test_case("a key that an open menu has no use for closes it", `Quick, () =>
    with_listener(({ open_menu, key, closed, _ }) => {
      open_menu();
      key("ArrowDown");
      key("Shift");
      check(int, "its own keys, and a modifier alone", 0, closed^);
      key("ArrowRight");
      key("ArrowRight");
      check(int, "an arrow it doesn't take", 1, closed^);
    })
  ),
  test_case("the wheel closes the right-click menu", `Quick, () =>
    with_listener(
      ~config=(module Util.ContextMenuListener.Config),
      ({ open_menu, wheel, closed, _ }) => {
        open_menu();
        wheel();
        check(int, "closed", 1, closed^);
      },
    )
  ),
];

/* --- OpenMenu --- */

let open_menu_tests = [
  test_case(
    "the page has one open menu, and only its owner closes it",
    `Quick,
    () => {
      module OpenMenu = Util.OpenMenu;
      let run = Effect.Expert.handle(~on_exn=raise);
      let redraws = ref(0);
      let menu = (probe, element): OpenMenu.owner => {
        probe: Haz3lcore.Id.mk_str(probe),
        element,
      };
      let sample = menu("p", "sample");
      let column = menu("p", "column");
      let other = menu("q", "column");
      let shows = (msg, expected) =>
        check(
          list(bool),
          msg,
          expected,
          List.map([sample, column, other], ~f=OpenMenu.is_open),
        );
      OpenMenu.redraw := (() => Effect.of_sync_fun(() => incr(redraws), ()));
      Exn.protect(
        ~f=
          () => {
            /* made before the other menu opens, as a view's handlers are */
            let close_sample = OpenMenu.close(sample);
            run(OpenMenu.toggle(sample));
            shows("the sample's", [true, false, false]);
            run(OpenMenu.toggle(column));
            shows("the column's, in its place", [false, true, false]);
            run(close_sample);
            run(OpenMenu.update(sample, SetSelected(1)));
            shows("a late request changes nothing", [false, true, false]);
            check(int, "nor draws again", 2, redraws^);
            run(OpenMenu.toggle(other));
            shows("another probe's", [false, false, true]);
            check(
              bool,
              "which its own view shows",
              true,
              Option.is_some(OpenMenu.of_probe(other.probe))
              && Option.is_none(OpenMenu.of_probe(column.probe)),
            );
            /* on its own sample: the listener closes it, before the toggle */
            OpenMenu.press(~in_its_cell=true);
            run(OpenMenu.close(other));
            run(OpenMenu.toggle(other));
            shows(
              "a press that closed it doesn't open it",
              [false, false, false],
            );
            OpenMenu.press(~in_its_cell=true);
            run(OpenMenu.toggle(other));
            shows("the next press does", [false, false, true]);
            /* on its double in another cell */
            OpenMenu.press(~in_its_cell=false);
            run(OpenMenu.close(other));
            run(OpenMenu.toggle(other));
            shows(
              "a press in another cell opens it there",
              [false, false, true],
            );
            /* on another's */
            OpenMenu.press(~in_its_cell=true);
            run(OpenMenu.close(other));
            run(OpenMenu.toggle(sample));
            shows("nor does it keep another closed", [true, false, false]);
            /* the test page has no elements, but in a cell not selected */
            with_props(
              document(),
              [
                (
                  "getElementById",
                  Js.Unsafe.inject(
                    Js.wrap_callback(_ => Js.some(Js.Unsafe.obj([||]))),
                  ),
                ),
              ],
              OpenMenu.close_undrawn,
            );
            shows("left out by a render", [false, false, false]);
          },
        ~finally=() => OpenMenu.redraw := (() => Effect.Ignore),
      );
    },
  ),
];

/* --- The One / Many control --- */

let window_tests = [
  test_case(
    "each half of One / Many sets its own mode",
    `Quick,
    () => {
      let before = Haz3lcore.ProbeProj.Settings.s^;
      let press = i =>
        Web.ProbeControls.samples_toggle(
          ~explain_this_inject=_ => Effect.Ignore,
          ~is_new=false,
        )
        |> H.unsafe_convert_exn
        |> H.select(~selector=".segment")
        |> List.nth_exn(_, i)
        |> H.trigger(~event_name="onpointerdown");
      let window = () => Haz3lcore.ProbeProj.Settings.s^.window;
      let is_many = msg =>
        check(
          bool,
          msg,
          true,
          switch (window()) {
          | Many => true
          | Single => false
          },
        );
      let is_one = msg =>
        check(
          bool,
          msg,
          true,
          switch (window()) {
          | Single => true
          | Many => false
          },
        );
      Exn.protect(
        ~f=
          () => {
            press(1);
            is_many("Many");
            press(1);
            is_many("Many again: no change");
            press(0);
            is_one("One");
          },
        ~finally=() => Haz3lcore.ProbeProj.Settings.s := before,
      );
    },
  ),
];

let tests = (
  "FloatingMenus",
  floating_tests @ listener_tests @ open_menu_tests @ window_tests,
);
