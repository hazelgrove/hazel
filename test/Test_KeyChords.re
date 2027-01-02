open Alcotest;
open Util;
open Haz3lcore;
module H = Virtual_dom_test_helpers.Node_helpers;
module Js = Js_of_ocaml.Js;
module Effect = Ui_effect;

/* The keys that each place takes, and that it takes no others: a chord that a
   place does not name does nothing there and is left to the browser. A place
   that takes a key only with some modifiers must ask about all of them (#3525:
   a probe took Ctrl+Shift+C as its Ctrl+C).

   Not here, as they take every key on purpose: the recorder of a shortcut, and
   the text fields of colors and livelits, which only keep keys from the editor.
   Other projectors have no keys of their own; the editor around them hears
   what is pressed in them. */

/* A key press, by what is held rather than by what Key.t makes of it */
type press = {
  sys: Key.sys,
  shift: bool,
  ctrl: bool,
  alt: bool,
  /* Cmd, or the Windows key */
  os: bool,
  caps: bool,
  /* without the capital that Shift and Caps Lock make of a letter */
  key: string,
};

/* As the tables below write it: "meta" is Cmd on a Mac and Ctrl elsewhere. */
let name = ({ sys, shift, ctrl, alt, os, caps: _, key }: press): string => {
  let (os_name, ctrl_name) =
    switch (sys) {
    | Mac => ("meta", "ctrl")
    | PC => ("windows", "meta")
    };
  [(os, os_name), (ctrl, ctrl_name), (alt, "alt"), (shift, "shift")]
  |> List.filter_map(~f=((held, name)) => held ? Some(name) : None)
  |> (held => String.concat(~sep="+", held @ [key]));
};

let show = (p: press): string =>
  name(p)
  ++ (
    switch (p.sys) {
    | Mac => " on a Mac"
    | PC => " on a PC"
    }
  )
  ++ (p.caps ? ", Caps Lock on" : "");

let letters = String.to_list("abcdefghijklmnopqrstuvwxyz");
let keys: list(string) =
  List.map(letters, ~f=String.of_char)
  @ ["0", "1", "+", "-", "=", "/", ".", "[", "]", "\"", " "]
  /* what Option makes of F, T, L and M */
  @ ["ƒ", "†", "¬", "µ"]
  @ ["ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown", "Home", "End"]
  @ ["Enter", "Escape", "Tab", "Backspace", "Delete", "PageUp", "Shift"]
  @ List.init(12, ~f=n => "F" ++ string_of_int(n + 1));

let presses = (): list(press) => {
  let either = f => List.concat_map([false, true], ~f);
  List.concat_map([Key.Mac, PC], ~f=sys =>
    either(shift =>
      either(ctrl =>
        either(alt =>
          either(os =>
            either(caps =>
              List.map(keys, ~f=key =>
                {
                  sys,
                  shift,
                  ctrl,
                  alt,
                  os,
                  caps,
                  key,
                }
              )
            )
          )
        )
      )
    )
  );
};

/* ---- The places ---- */

type taken = {
  /* the browser was kept from it */
  prevented: bool,
  /* the elements around the place, and the document, do not hear it */
  stopped: bool,
  /* something was done */
  did: bool,
};

type place = {
  place: string,
  /* the keys it takes, whatever state it is in */
  takes: Key.sys => list(string),
  /* the keys it takes only at times */
  may_take: Key.sys => list(string),
  /* the keys it leaves to the page and to the command palette, which hear only
     what the place does not stop */
  passes_on: Key.sys => list(string),
  /* Chords reserved here even when the editor rejects the action. */
  stops: list(string),
  /* whether it also takes what types a character */
  types: bool,
  press: Js.t(Js_of_ocaml.Dom_html.keyboardEvent) => unit,
};

let did = ref(false);
let prevented = ref(false);
let stopped = ref(false);
let act = _ => Effect.of_sync_fun(() => did := true, ());

let key_of = Key.mk(KeyDown);
let if_some = (action: option('a)): unit =>
  if (Option.is_some(action)) {
    did := true;
    prevented := true;
    stopped := true;
  };

let both = (keys, _: Key.sys) => keys;
let none = both([]);

let undo_keys = (sys: Key.sys) =>
  ["meta+z", "meta+shift+z"] @ (Poly.equal(sys, Key.PC) ? ["meta+y"] : []);
let page_and_palette_keys = sys =>
  undo_keys(sys)
  @ ["meta+p", "meta+k", Poly.equal(sys, Key.PC) ? "alt+p" : "ctrl+p"];

let with_mods = (mods, keys) => List.map(keys, ~f=key => mods ++ key);
let arrows = ["ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown"];

let debug_keys =
  with_mods(
    "shift+",
    ["F1", "F2", "F3", "F4", "F5", "F6", "F7", "F8", "F9"],
  );

let editor_keys = (sys: Key.sys): list(string) =>
  arrows
  @ ["Home", "End", "Backspace", "Delete", "Escape", "Enter", "Tab"]
  @ with_mods(
      "shift+",
      arrows @ ["Home", "End", "Backspace", "Delete", "Enter"],
    )
  /* the context menu, and what a developer prints */
  @ ["shift+F10"]
  @ debug_keys
  @ with_mods(
      "meta+",
      ["c", "s", "v", "x", "/", ".", "[", "]"]
      @ ["Backspace", "ArrowLeft", "ArrowRight"],
    )
  @ with_mods("meta+shift+", arrows @ ["/", ".", "[", "]"])
  @ with_mods("alt+", ["Backspace", "Delete", "ArrowLeft", "ArrowRight"])
  @ with_mods("alt+shift+", ["ArrowLeft", "ArrowRight"])
  @ (
    switch (sys) {
    | Mac =>
      with_mods("meta+", ["ArrowUp", "ArrowDown"])
      @ with_mods("alt+shift+", ["ArrowUp", "ArrowDown"])
      @ with_mods("ctrl+", ["a", "e"])
    | PC =>
      with_mods("meta+", ["Delete", "Home", "End"])
      @ with_mods("meta+shift+", ["Home", "End", "Backspace"])
    }
  );

/* Cmd+Enter focuses a probe when one is present. */
let editor_may = both(["meta+Enter"]);

/* Only navigation, selection and copying make sense in the stepper. */
let selectable_keys = (sys: Key.sys) =>
  arrows
  @ ["Home", "End", "Escape"]
  @ with_mods("shift+", arrows @ ["Home", "End"])
  @ with_mods("meta+", ["c", "ArrowLeft", "ArrowRight"])
  @ with_mods("meta+shift+", arrows)
  @ with_mods("alt+", ["ArrowLeft", "ArrowRight"])
  @ with_mods("alt+shift+", ["ArrowLeft", "ArrowRight"])
  @ (
    switch (sys) {
    | Mac =>
      with_mods("meta+", ["ArrowUp", "ArrowDown"])
      @ with_mods("alt+shift+", ["ArrowUp", "ArrowDown"])
      @ with_mods("ctrl+", ["a", "e"])
    | PC =>
      with_mods("meta+", ["Home", "End"])
      @ with_mods("meta+shift+", ["Home", "End"])
    }
  );

let fire = (node: H.t, evt): unit =>
  H.trigger(
    node,
    ~event_name="onkeydown",
    ~extra_fields=
      List.map(
        [
          "target",
          "key",
          "code",
          "shiftKey",
          "ctrlKey",
          "altKey",
          "metaKey",
          "getModifierState",
          "stopPropagation",
          "preventDefault",
        ],
        ~f=field =>
        (field, Js.Unsafe.get(evt, field))
      ),
  );

/* A handler on an element of its own: only an event's handlers can keep the
   browser from it. */
let fire_at = (handler): (Js.t(Js_of_ocaml.Dom_html.keyboardEvent) => unit) =>
  fire(
    H.unsafe_convert_exn(
      Virtual_dom.Vdom.(
        Node.div(~attrs=[Attr.on_keydown_js_of_ocaml(handler)], [])
      ),
    ),
  );

let editor_model = () =>
  Web.CodeWithStatics.Model.mk(
    Editor.Model.mk(~root=Exp, Test_TabDispatch.padding_zipper("1 + ¦2")),
  );

let editable = (): Web.EditMode.t('a, unit) =>
  Editable({
    inject: act,
    escape: act,
    take_focus: act,
    focus: Some(),
  });

let editor_place = (place, view): place => {
  place,
  takes: editor_keys,
  may_take: editor_may,
  passes_on: page_and_palette_keys,
  stops: debug_keys,
  types: true,
  press: fire(H.unsafe_convert_exn(view)),
};
let probe_place = (~drawer_mode_active: bool): place => {
  let info = Test_ProbeDrawer.probe([Test_ProbeDrawer.table(1)]);
  {
    place: "a probe" ++ (drawer_mode_active ? " with its drawer open" : ""),
    takes: (sys: Key.sys) =>
      arrows
      @ ["Home", "Enter", "Escape", " ", "p", "/", "shift+/"]
      @ with_mods("shift+", ["Escape", "ArrowLeft", "ArrowRight"])
      @ with_mods("meta+", ["c", "Enter"] @ arrows)
      @ (Poly.equal(sys, Key.PC) ? ["alt+ArrowLeft", "alt+ArrowRight"] : []),
    may_take: none,
    passes_on: sys =>
      ["meta+shift+c", "meta+e", "meta+shift+s"] @ page_and_palette_keys(sys),
    stops: [],
    types: false,
    press:
      fire(
        Test_ProbeKeys.probe_node(
          ~parent=act,
          ~local=act,
          ~drawer_mode_active,
          info,
        ),
      ),
  };
};

/* The text has two lines, and the caret is between them or at either end. */
let text_place = (~caret: int): place => {
  let id = Id.mk_str("text");
  let fire = fire_at(TextAreaProj.key_handler(id, ~parent=act));
  let text =
    Js.Unsafe.fun_call(
      Js.Unsafe.eval_string(
        {|((id, caret) => Object.assign(new HTMLElement(), {
          id, tagName: "TEXTAREA", value: "a\nb", selectionStart: caret,
          selectionEnd: caret, blur() {}, focus() {}, closest: () => null,
          classList: {contains: () => false}}))|},
      ),
      [|
        Js.Unsafe.inject(Js.string(Id.cls(id))),
        Js.Unsafe.inject(caret),
      |],
    );
  {
    place: "a projected text, at " ++ string_of_int(caret),
    takes: (sys: Key.sys) =>
      ["\"", "shift+\"", "meta+z", "meta+shift+z"]
      @ (
        switch (sys) {
        | Mac => ["alt+\"", "alt+shift+\""]
        | PC => ["meta+y"]
        }
      ),
    may_take:
      both(
        arrows @ ["Backspace", "Delete", "shift+Backspace", "shift+Delete"],
      ),
    /* it keeps the browser's own undo from the text, and the page undoes */
    passes_on: undo_keys,
    stops: [],
    types: false,
    press: evt =>
      FakePage.with_props(FakePage.document(), [("activeElement", text)], () =>
        fire(evt)
      ),
  };
};

let menu_place = (~sub: bool): place => {
  let items =
    Menu.[
      action_item("Copy", ()),
      submenu_item("More", [action_item("Cut", ())]),
    ];
  let menu = Menu.(sub ? update(EnterSubmenu("More"), opened) : opened);
  {
    place: "an open menu" ++ (sub ? ", in a submenu" : ""),
    takes: both(["ArrowUp", "ArrowDown", "Enter", "Escape"]),
    may_take: both(["ArrowLeft", "ArrowRight"]),
    passes_on: page_and_palette_keys,
    stops: [],
    types: false,
    press: evt =>
      if_some(
        Menu.key_dispatcher(
          ~items,
          ~dispatch_menu=act,
          ~dispatch_action=act,
          menu,
          key_of(evt),
        ),
      ),
  };
};

let page_place: place = {
  place: "the page",
  takes: both(["shift+F7"]),
  may_take: none,
  passes_on: page_and_palette_keys,
  stops: [],
  types: false,
  press: evt => if_some(Web.Page.View.page_action(key_of(evt))),
};

/* The bar stops at its first entry here, but says so to the program. */
let stack_bar_place = (): place => {
  let globals = Web.Globals.Model.init();
  {
    place: "the call stack bar",
    takes: both(["ArrowLeft", "ArrowRight"]),
    may_take: both(["Enter"]),
    passes_on: page_and_palette_keys,
    stops: [],
    types: false,
    press:
      fire(
        H.unsafe_convert_exn(
          Web.SampleFocusBar.view(
            ~globals={
              ...globals,
              inject_global: act,
              settings: {
                ...globals.settings,
                autoprobe_mode: All,
              },
            },
            ~refractors=Refractors.init,
            ~info_map=Language.Statics.Map.empty,
            ~indicated_id=None,
          ),
        ),
      ),
  };
};

let places = (): list(place) => [
  editor_place(
    "the editor",
    Web.CodeEditable.View.view(
      ~shown=true,
      ~globals=Web.Globals.Model.init(),
      ~signal=_ => Effect.Ignore,
      ~edit_mode=editable(),
      ~lines=false,
      ~dynamics=Language.Dynamics.Map.empty,
      editor_model(),
    ),
  ),
  {
    /* the terms of the stepper; it hears no keys anywhere else */

    ...
      editor_place(
        "code that can only be selected",
        Web.CodeSelectable.View.view(
          ~globals=Web.Globals.Model.init(),
          ~signal=_ => Effect.Ignore,
          ~edit_mode=editable(),
          ~lines=false,
          ~dynamics=Language.Dynamics.Map.empty,
          editor_model(),
        ),
      ),
    takes: selectable_keys,
    passes_on: sys =>
      ["Tab", "a", "meta+x", "meta+v"] @ page_and_palette_keys(sys),
    may_take: none,
    types: false,
  },
  probe_place(~drawer_mode_active=false),
  probe_place(~drawer_mode_active=true),
  text_place(~caret=0),
  text_place(~caret=1),
  text_place(~caret=3),
  menu_place(~sub=false),
  menu_place(~sub=true),
  page_place,
  stack_bar_place(),
];

/* ---- The laws ---- */

let event_of = (p: press): Js.t(Js_of_ocaml.Dom_html.keyboardEvent) => {
  let is_letter = String.length(p.key) == 1 && Char.is_alpha(p.key.[0]);
  let capital = is_letter && !Bool.equal(p.shift, p.caps);
  let evt =
    Test_Keyboard.keydown(
      ~shift=p.shift,
      ~ctrl=p.ctrl,
      ~cmd=p.os,
      ~alt=p.alt,
      capital ? String.uppercase(p.key) : p.key,
    );
  Js.Unsafe.set(evt, "target", Test_PaletteHotkeys.target(~in_probe=false));
  Js.Unsafe.set(
    evt,
    "stopPropagation",
    Js.wrap_callback(() => stopped := true),
  );
  Js.Unsafe.set(
    evt,
    "preventDefault",
    Js.wrap_callback(() => prevented := true),
  );
  evt;
};

let take =
    (place: place, evt: Js.t(Js_of_ocaml.Dom_html.keyboardEvent)): taken => {
  did := false;
  prevented := false;
  stopped := false;
  place.press(evt);
  {
    prevented: prevented^,
    stopped: stopped^,
    did: did^,
  };
};

/* On a page with a closed command palette and a clipboard */
let on_page = (f: unit => unit): unit => {
  let page =
    Js.Unsafe.eval_string(
      {|({getElementById: id => id === "ninja-keys" ? {opened: false} : null,
          navigator: globalThis.navigator ??= {},
          clipboard: {writeText() {}, readText: () => ({then() {}})}})|},
    );
  let of_page = field => (field, Js.Unsafe.get(page, field));
  let was = Os.is_mac^;
  let scheduled = FocusEffect.scheduled^;
  Exn.protect(
    ~f=
      () =>
        FakePage.with_props(
          Js.Unsafe.get(page, "navigator"), [of_page("clipboard")], () =>
          FakePage.with_props(
            FakePage.document(),
            [of_page("getElementById")],
            f,
          )
        ),
    ~finally=
      () => {
        Os.is_mac := was;
        FocusEffect.scheduled := scheduled;
      },
  );
};

type named =
  | Always
  | AtTimes
  | Not;

/* Only named chords may cause an action or suppress the browser. */
let only_what_is_named = (named, result) =>
  switch (named) {
  | Always
  | AtTimes => true
  | Not => !result.prevented && !result.did
  };

/* Every unconditional binding works even when Caps Lock changes the case. */
let all_that_is_named = (named, result) =>
  switch (named) {
  | Always => result.prevented || result.did
  | AtTimes
  | Not => true
  };

/* A PC history key handled in Hazel must keep the browser on the page. */
let stays_in_hazel = (p: press, named, result) =>
  switch (p.sys, named, name(p)) {
  | (PC, Always, "alt+ArrowLeft" | "alt+ArrowRight") => result.prevented
  | _ => true
  };

/* A surrounding handler must hear every key delegated to it. */
let what_is_passed_on = (passed_on, result) => !(passed_on && result.stopped);

/* An editor debug key must never reach the page, even in selectable code. */
let debug_stays_in_editor = (reserved, result) => !reserved || result.stopped;

let check_place = (presses, place: place, sys) => {
  Os.is_mac := Poly.equal(sys, Key.Mac);
  let set = names => Set.of_list((module String), names);
  let takes = set(place.takes(sys));
  let may_take = set(place.may_take(sys));
  let passes_on = set(place.passes_on(sys));
  let stops = set(place.stops);
  List.iter(presses, ~f=p =>
    if (Poly.equal(p.sys, sys)) {
      let key = name(p);
      let types =
        place.types
        && !(p.ctrl || p.os || p.alt && Poly.equal(p.sys, Key.PC))
        && Unicode.length(p.key) == 1;
      let named =
        Set.mem(may_take, key)
          ? AtTimes : types || Set.mem(takes, key) ? Always : Not;
      let result = take(place, event_of(p));
      let require = (property, holds) =>
        if (!holds) {
          fail(property ++ ": " ++ place.place ++ ": " ++ show(p));
        };
      require("only named chords", only_what_is_named(named, result));
      require("all named chords", all_that_is_named(named, result));
      require(
        "history keys stay in Hazel",
        stays_in_hazel(p, named, result),
      );
      require(
        "debug keys stay in the editor",
        debug_stays_in_editor(Set.mem(stops, key), result),
      );
      require(
        "delegated keys bubble",
        what_is_passed_on(Set.mem(passes_on, key), result),
      );
    }
  );
};

let check_all = (generate, ()) => {
  let presses = generate();
  on_page(() =>
    List.iter(places(), ~f=place =>
      List.iter([Key.Mac, PC], ~f=check_place(presses, place))
    )
  );
};

/* Keep the regressions in the quick suite. The full matrix also tries
   unrelated keys and combinations of three and four modifiers. */
let regressions = () =>
  List.filter(presses(), ~f=p =>
    List.mem(
      [
        "meta+shift+c",
        "meta+c",
        "ctrl+c",
        "meta+s",
        "meta+shift+s",
        "meta+shift+e",
        "meta+shift+/",
        "meta+shift+.",
        "meta+shift+[",
        "meta+shift+]",
        "alt+ArrowLeft",
        "alt+ArrowRight",
        "alt+f",
        "alt+l",
        "alt+t",
        "p",
        "meta+p",
        "alt+p",
        "ctrl+p",
        "meta+y",
        "F12",
        "shift+Tab",
        "meta+z",
        "meta+shift+z",
        "Tab",
        "a",
        "meta+x",
        "meta+v",
        "shift+F7",
        "shift+F11",
        "shift+F12",
        "shift+Enter",
        "shift+ArrowDown",
        "shift+Escape",
        "meta+alt+shift+\"",
      ],
      name(p),
      ~equal=String.equal,
    )
  );

/* A browser that fills in a form can send a keydown without a key. */
let no_key = () =>
  on_page(() =>
    List.iter(
      places(),
      ~f=place => {
        let evt =
          event_of({
            sys: PC,
            shift: false,
            ctrl: false,
            alt: false,
            os: false,
            caps: false,
            key: "",
          });
        Js.Unsafe.delete(evt, "key");
        let { did, prevented, stopped: _ } = take(place, evt);
        check(bool, place.place, false, did || prevented);
      },
    )
  );

/* What browsers do with Ctrl or Cmd that a page has no business with: Inspect
   Element and the console, tabs and windows, find, reload, the address, zoom */
let browsers_own = () => {
  let own =
    with_mods("meta+", ["f", "j", "l", "n", "r", "t", "w", "Tab"])
    @ with_mods("meta+", ["+", "-", "=", "0"])
    @ with_mods("meta+shift+", ["c", "i", "j", "n", "p", "r", "t", "w"])
    @ with_mods("meta+shift+", ["Tab"])
    @ ["F5", "F11"];
  List.iter(places(), ~f=place =>
    List.iter([Key.Mac, PC], ~f=sys =>
      check(
        list(string),
        place.place,
        [],
        List.filter(own, ~f=key =>
          List.mem(
            place.takes(sys) @ place.may_take(sys),
            key,
            ~equal=String.equal,
          )
        ),
      )
    )
  );
};

/* A slash typed with Shift must reach comment toggling. */
let shifted_slash = () => {
  let slash = Test_ArrowEscape.plain_key("/");
  switch (
    Web.CodeEditable.View.dispatch_key(
      editor_model(),
      {
        ...slash,
        ctrl: Down,
        shift: Down,
      },
    )
  ) {
  | Action(Perform(ToggleLineComment)) => ()
  | _ => fail("Ctrl+Shift+/ should toggle a line comment")
  };
};

/* Empty Copy/Cut returns NothingSelected only for the exact Meta+C/X chords,
   and a read-only editor ignores Cut/Paste even when nothing is selected. */
let empty_and_read_only_clipboard = () => {
  let empty = editor_model();
  let selected =
    Web.CodeWithStatics.Model.mk(
      Editor.Model.mk(
        ~root=Exp,
        Test_Editing.perform(
          Test_TabDispatch.padding_zipper("1 + ¦2"),
          [Select(All)],
        ),
      ),
    );
  let show_dispatch: Web.CodeEditable.View.key_dispatch => string =
    fun
    | Copy => "Copy"
    | Cut => "Cut"
    | Paste => "Paste"
    | NothingSelected => "NothingSelected"
    | Escape(_) => "Escape"
    | Action(_) => "Action"
    | Ignore => "Ignore";
  let meta_key = (~shift=false, ~alt=false, sys: Key.sys, name) => {
    let base = {
      ...Test_ArrowEscape.plain_key(name),
      sys,
      shift: shift ? Down : Up,
      alt: alt ? Down : Up,
    };
    switch (sys) {
    | Mac => {
        ...base,
        meta: Down,
      }
    | PC => {
        ...base,
        ctrl: Down,
      }
    };
  };
  let expect = (~read_only=false, label, model, key, expected) =>
    check(
      string,
      label,
      show_dispatch(expected),
      show_dispatch(
        Web.CodeEditable.View.dispatch_key(~read_only, model, key),
      ),
    );
  List.iter(
    [Key.Mac, PC],
    ~f=sys => {
      List.iter(
        ["c", "C"],
        ~f=c => {
          expect("empty copy", empty, meta_key(sys, c), NothingSelected);
          expect("selected copy", selected, meta_key(sys, c), Copy);
          expect(
            "read-only empty copy",
            ~read_only=true,
            empty,
            meta_key(sys, c),
            NothingSelected,
          );
          expect(
            "read-only selected copy",
            ~read_only=true,
            selected,
            meta_key(sys, c),
            Copy,
          );
          expect(
            "extra shift on copy",
            empty,
            meta_key(~shift=true, sys, c),
            Ignore,
          );
          expect(
            "extra alt on copy",
            empty,
            meta_key(~alt=true, sys, c),
            Ignore,
          );
        },
      );
      List.iter(
        ["x", "X"],
        ~f=x => {
          expect("empty cut", empty, meta_key(sys, x), NothingSelected);
          expect("selected cut", selected, meta_key(sys, x), Cut);
          expect(
            "read-only empty cut",
            ~read_only=true,
            empty,
            meta_key(sys, x),
            Ignore,
          );
          expect(
            "read-only selected cut",
            ~read_only=true,
            selected,
            meta_key(sys, x),
            Ignore,
          );
          expect(
            "extra shift on cut",
            empty,
            meta_key(~shift=true, sys, x),
            Ignore,
          );
          expect(
            "extra alt on cut",
            empty,
            meta_key(~alt=true, sys, x),
            Ignore,
          );
        },
      );
      expect(
        "read-only paste",
        ~read_only=true,
        empty,
        meta_key(sys, "v"),
        Ignore,
      );
    },
  );
};

let tests = (
  "KeyChords",
  [
    test_case(
      "only and all named chords, with delegated keys passed on",
      `Quick,
      check_all(regressions),
    ),
    test_case(
      "all modifiers and both letter cases at every focus",
      `Slow,
      check_all(presses),
    ),
    test_case(
      "Shift can produce the slash for comments",
      `Quick,
      shifted_slash,
    ),
    test_case(
      "empty Copy/Cut matches exact chords and read-only leaves Cut/Paste",
      `Quick,
      empty_and_read_only_clipboard,
    ),
    test_case("a keydown without a key does nothing", `Quick, no_key),
    test_case(
      "the browser's own keys are named nowhere",
      `Quick,
      browsers_own,
    ),
  ],
);
