open Alcotest;
open Util;
module A = Web.ShortcutAction;
module Js = Js_of_ocaml.Js;

/* Undo and Redo run from the palette's hotkeys alone, on the keys the user
   gave them, also with the focus in the text field of a projector. */

let new_undo = [("Undo", Some("ctrl+u"))];

/* What a hotkey runs from the page's palette */
let run = (~overrides, hotkey: string): list(string) => {
  let model = Test_Undo.mk_model().current;
  let ran = ref([]);
  let cursor =
    Web.Page.Selection.get_cursor_info(
      ~inject=
        a =>
          Ui_effect.of_sync_fun(
            () => ran := ran^ @ [Web.Page.Update.show(a)],
            (),
          ),
      ~selection=model.selection,
      model,
    );
  List.map(
    cursor.contextual_actions,
    ~f=Web.NinjaKeys.apply_override(~overrides),
  )
  |> List.filter(~f=(a: Web.ContextualAction.t) =>
       Option.equal(String.equal, a.hotkey, Some(hotkey))
     )
  |> List.filter_map(~f=(a: Web.ContextualAction.t) => a.update_action)
  |> List.iter(~f=Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn);
  ran^;
};

let one_place = () =>
  Test_Keyboard.on(
    PC,
    () => {
      let undo = [Web.Page.Update.show(Test_Undo.undo)];
      let redo = [Web.Page.Update.show(Test_Undo.redo)];
      let is = (name, ~overrides, expected, hotkey) =>
        check(list(string), name, expected, run(~overrides, hotkey));
      is("Ctrl+Z", ~overrides=[], undo, "ctrl+z");
      is("Ctrl+Shift+Z", ~overrides=[], redo, "ctrl+shift+z");
      is("the new key", ~overrides=new_undo, undo, "ctrl+u");
      is("the old key", ~overrides=new_undo, [], "ctrl+z");
      List.iter([("z", false), ("Z", true)], ~f=((key, shift)) =>
        check(
          bool,
          "the page does not run it as well",
          true,
          Test_Keyboard.press(~ctrl=true, ~shift, key)
          |> Web.Page.View.page_action
          |> Option.is_none,
        )
      );
    },
  );

/* An element that [closest] finds by this part of a selector: a text field's
   class, or a tag */
let target = (part: string): Js.Unsafe.any => {
  let closest = selector =>
    String.split(Js.to_string(selector), ~on=',')
    |> List.exists(~f=s => String.equal(String.strip(s), part))
      ? Js.some(Js.Unsafe.obj([||])) : Js.null;
  Js.Unsafe.obj([|
    ("tagName", Js.Unsafe.inject(Js.string("TEXTAREA"))),
    ("closest", Js.Unsafe.inject(Js.wrap_callback(closest))),
  |]);
};

let in_text = () => {
  let accepts = (part, action) =>
    Web.NinjaKeys.accepts(
      action,
      Js.Unsafe.obj([|("target", target(part))|]),
    );
  let accepted = part =>
    List.filter(A.all, ~f=accepts(part)) |> List.map(~f=A.label);
  List.iter([".text-projector-input", ".cp-text", "select"], ~f=part =>
    check(list(string), part, ["Undo", "Redo"], accepted(part))
  );
  check(bool, "elsewhere", true, accepts(".code-editor", SelectAll));
};

/* hotkeys-js sees a key only if prebundle.js lets it; Ctrl+K must stay
   eligible in fields for configured Undo/Redo while suppressing only the
   palette-opening handler. */
let hotkeys_hear = () => {
  let js =
    Test_BrowserCheck.run_prebundle(
      {|
  var records = [];
  var hotkeys = function (key, method) {
    if (!key) return;
    key.split(",").forEach(function (k) {
      records.push({ key: k.trim(), method: method });
    });
  };
  hotkeys.unbind = function () {};
  var Algebrite = {};
  var window = {};
  var document = { addEventListener: function () {} };
  function Lit() {}
  Lit.prototype.update = function () {};
  function NinjaKeys() { this.openHotkey = "cmd+k,ctrl+k"; this.visible = false; }
  NinjaKeys.prototype = Object.create(Lit.prototype);
  NinjaKeys.prototype.open = function () { this.visible = true; this.opens = (this.opens || 0) + 1; };
  NinjaKeys.prototype.close = function () { this.visible = false; };
  NinjaKeys.prototype._flattern = function (data) { return data; };
  NinjaKeys.prototype._registerInternalHotkeys = function () {
    var self = this;
    if (this.openHotkey) {
      hotkeys(this.openHotkey, function (event) {
        event.preventDefault();
        self.visible ? self.close() : self.open();
      });
    }
  };
  |}
      ++ Test_BrowserCheck.marker
      ++ {|
  var palette = new NinjaKeys();
  palette._registerInternalHotkeys();
  return {
    filter: hotkeys.filter,
    refresh: function (data) {
      palette.data = data;
      palette.update(new Map([["data", undefined]]));
    },
    press: function (hotkey, event) {
      var prevented = false;
      event.preventDefault = function () { prevented = true; };
      if (!hotkeys.filter(event)) return { filtered: false, prevented: false, opens: palette.opens || 0 };
      records.forEach(function (r) { if (r.key === hotkey) r.method(event); });
      return { filtered: true, prevented: prevented, opens: palette.opens || 0 };
    },
  };
  |},
    );
  let filter = Js.Unsafe.get(js, "filter");
  let hears = (part, key) =>
    Js.Unsafe.fun_call(
      filter,
      [|
        Js.Unsafe.obj([|
          ("target", target(part)),
          ("key", Js.Unsafe.inject(Js.string(key))),
          ("ctrlKey", Js.Unsafe.inject(Js._true)),
        |]),
      |],
    )
    |> Js.to_bool;
  List.iter(
    [".text-projector-input", ".cp-text", "select"],
    ~f=part => {
      check(bool, part ++ ", Ctrl+U", true, hears(part, "u"));
      check(bool, part ++ ", Ctrl+K", true, hears(part, "k"));
    },
  );
  check(bool, "another text field", false, hears(".chat-input", "u"));
  /* Press Ctrl+K in a text projector when Undo is NOT on Ctrl+K:
     palette stays shut and default is not prevented. */
  let press_k = part =>
    Js.Unsafe.meth_call(
      js,
      "press",
      [|
        Js.Unsafe.inject(Js.string("ctrl+k")),
        Js.Unsafe.obj([|
          ("target", target(part)),
          ("key", Js.Unsafe.inject(Js.string("k"))),
          ("ctrlKey", Js.Unsafe.inject(Js._true)),
        |]),
      |],
    );
  let unbound = press_k(".text-projector-input");
  check(
    bool,
    "unbound Ctrl+K in field does not prevent native edit",
    false,
    Js.to_bool(Js.Unsafe.get(unbound, "prevented")),
  );
  check(
    int,
    "Ctrl+K in field does not open palette",
    0,
    Js.Unsafe.get(unbound, "opens"),
  );
  /* Now assign Undo to Ctrl+K: Undo runs in the field, palette stays shut. */
  let undos = ref(0);
  let undo_item =
    Web.ContextualAction.of_shortcut(
      ~action=Ui_effect.of_sync_fun(() => incr(undos), ()),
      Undo,
    );
  let _ =
    Js.Unsafe.meth_call(
      js,
      "refresh",
      [|
        Web.NinjaKeys.data(
          ~overrides=[("Undo", Some("ctrl+k"))],
          [undo_item],
        ),
      |],
    );
  let bound = press_k(".text-projector-input");
  check(int, "Ctrl+K Undo runs in text field", 1, undos^);
  check(
    int,
    "Ctrl+K Undo in field does not open palette",
    0,
    Js.Unsafe.get(bound, "opens"),
  );
};

let text_area = () => {
  let node =
    Test_ProbeKeys.node([
      Virtual_dom.Vdom.Attr.on_keydown_js_of_ocaml(
        Haz3lcore.TextAreaProj.key_handler(Id.mk(), ~parent=_ =>
          Ui_effect.Ignore
        ),
      ),
    ]);
  let is = (name, ~stopped, ~prevented, ~ctrl, key) =>
    check(
      Test_ProbeKeys.outcome,
      name,
      {
        stopped,
        prevented,
      },
      Test_ProbeKeys.press(~ctrl, ~in_probe=false, node, key),
    );
  is("U types", ~stopped=true, ~prevented=false, ~ctrl=false, "u");
  is(
    "Ctrl+U may be the user's",
    ~stopped=false,
    ~prevented=false,
    ~ctrl=true,
    "u",
  );
  is(
    "Ctrl+Z is not the browser's",
    ~stopped=false,
    ~prevented=true,
    ~ctrl=true,
    "z",
  );
};

let color_text_and_event_helpers = () => {
  /* Null event target returns false for from_probe. */
  let null_evt: Js.t(Js_of_ocaml.Dom_html.keyboardEvent) =
    Js.Unsafe.obj([|("target", Js.Unsafe.inject(Js.null))|]);
  check(
    bool,
    "null target is not in probe",
    false,
    JsUtil.from_probe(null_evt),
  );
  /* run_in_color_text dispatches execCommand only when activeElement matches .cp-text. */
  let commands = ref([]);
  let mk_doc = active =>
    Js.Unsafe.obj([|
      ("activeElement", active),
      (
        "execCommand",
        Js.Unsafe.inject(
          Js.wrap_callback(cmd => {
            commands := commands^ @ [Js.to_string(cmd)];
            Js._true;
          }),
        ),
      ),
    |]);
  let mk_el = matches_cp =>
    Js.Unsafe.inject(
      Js.some(
        Js.Unsafe.obj([|
          (
            "matches",
            Js.Unsafe.inject(
              Js.wrap_callback(sel =>
                Js.bool(
                  matches_cp && String.equal(Js.to_string(sel), ".cp-text"),
                )
              ),
            ),
          ),
          ("closest", Js.Unsafe.inject(Js.wrap_callback(_ => Js.null))),
        |]),
      ),
    );
  Test_BrowserCheck.with_global(
    "document",
    Some(mk_doc(Js.Unsafe.inject(Js.null))),
    () => {
      check(
        bool,
        "null activeElement",
        false,
        JsUtil.run_in_color_text("undo"),
      );
      check(
        bool,
        "null activeElement has no focused probe",
        true,
        Option.is_none(JsUtil.focused_probe_id()),
      );
    },
  );
  Test_BrowserCheck.with_global(
    "document",
    Some(mk_doc(mk_el(false))),
    () => {
      check(
        bool,
        "non-.cp-text activeElement",
        false,
        JsUtil.run_in_color_text("undo"),
      );
      check(
        bool,
        "non-probe activeElement has no focused probe",
        true,
        Option.is_none(JsUtil.focused_probe_id()),
      );
    },
  );
  Test_BrowserCheck.with_global(
    "document",
    Some(mk_doc(mk_el(true))),
    () => {
      check(
        bool,
        ".cp-text activeElement runs command",
        true,
        JsUtil.run_in_color_text("undo"),
      );
      check(list(string), "execCommand called", ["undo"], commands^);
    },
  );
};

let tests = [
  (
    "UndoKeys",
    [
      test_case("Undo and Redo run from one place", `Quick, one_place),
      test_case("in a projector's text or a dropdown", `Quick, in_text),
      test_case("hotkeys-js hears those", `Quick, hotkeys_hear),
      test_case("the keys a text area keeps", `Quick, text_area),
      test_case(
        "color text undo and probe focus helpers",
        `Quick,
        color_text_and_event_helpers,
      ),
    ],
  ),
];
