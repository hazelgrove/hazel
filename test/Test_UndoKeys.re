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

/* hotkeys-js sees a key only if prebundle.js lets it */
let hotkeys_hear = () => {
  let filter =
    Test_BrowserCheck.run_prebundle(
      {|
  var hotkeys = function () {};
  var Algebrite = {};
  var window = {};
  var document = { addEventListener: function () {} };
  function NinjaKeys() {}
  |}
      ++ Test_BrowserCheck.marker
      ++ {| return hotkeys.filter; |},
    );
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
      check(bool, part ++ ", Ctrl+K", false, hears(part, "k"));
    },
  );
  check(bool, "another text field", false, hears(".chat-input", "u"));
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

let color_text_and_null_targets = () => {
  /* Events with no target never match probe, text projector, or dropdown. */
  let no_target: Js.t(Js_of_ocaml.Dom_html.event) =
    Js.Unsafe.obj([|("target", Js.Unsafe.inject(Js.null))|]);
  check(
    bool,
    "null target is not probe",
    false,
    JsUtil.from_probe(no_target),
  );
  check(
    bool,
    "null target is not text projector",
    false,
    JsUtil.from_text_projector(no_target),
  );
  check(
    bool,
    "null target is not dropdown",
    false,
    JsUtil.from_dropdown(no_target),
  );
  /* Without a browser document, run_in_color_text returns false. */
  check(
    bool,
    "run_in_color_text without document",
    false,
    JsUtil.run_in_color_text("undo"),
  );
  let ran = ref([]);
  let with_document = (activeElement, f) => {
    let prev = Js.Unsafe.get(Js.Unsafe.global, "document");
    let doc =
      Js.Unsafe.obj([|
        ("activeElement", activeElement),
        (
          "execCommand",
          Js.Unsafe.inject(
            Js.wrap_callback(cmd => {
              ran := ran^ @ [Js.to_string(cmd)];
              Js._true;
            }),
          ),
        ),
      |]);
    Js.Unsafe.set(Js.Unsafe.global, "document", doc);
    Exn.protect(~f, ~finally=() =>
      Js.Unsafe.set(Js.Unsafe.global, "document", prev)
    );
  };
  let el = matches =>
    Js.Unsafe.inject(
      Js.some(
        Js.Unsafe.obj([|
          (
            "matches",
            Js.Unsafe.inject(
              Js.wrap_callback(sel =>
                Js.bool(String.equal(Js.to_string(sel), matches))
              ),
            ),
          ),
        |]),
      ),
    );
  with_document(Js.Unsafe.inject(Js.null), () =>
    check(
      bool,
      "null activeElement",
      false,
      JsUtil.run_in_color_text("undo"),
    )
  );
  with_document(el(".code-editor"), () =>
    check(
      bool,
      "non-color activeElement",
      false,
      JsUtil.run_in_color_text("undo"),
    )
  );
  check(list(string), "no execCommand when unfocused", [], ran^);
  with_document(el(".cp-text"), () =>
    check(
      bool,
      "color text activeElement runs command",
      true,
      JsUtil.run_in_color_text("undo"),
    )
  );
  check(list(string), "execCommand received undo", ["undo"], ran^);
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
        "color text undo and null event targets",
        `Quick,
        color_text_and_null_targets,
      ),
    ],
  ),
];
