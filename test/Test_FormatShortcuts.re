open Alcotest;
open Haz3lcore;
open Web;
module A = ShortcutAction;
module Key = Util.Key;

/* Cmd+S and Cmd+Shift+S, from the bindings table to the edited program. The
   palette (NinjaKeys) binds each contextual action's hotkey, so pressing a key
   here runs the actions whose hotkey it is. */

let parse = (text: string): Zipper.t =>
  Parser.to_zipper(~root=Exp, text) |> Option.value_exn;

let editor = (text: string): CodeEditable.Model.t =>
  CodeEditable.Model.mk(Editor.Model.mk(parse(text), ~root=Exp));

let on_os = (~is_mac: bool, f: unit => unit): unit => {
  let saved = Util.Os.is_mac^;
  Util.Os.is_mac := is_mac;
  Exn.protect(~f, ~finally=() => Util.Os.is_mac := saved);
};

let press = (~overrides=[], hotkey: string): list(Action.t) => {
  let performed = ref([]);
  let inject = (a: CodeEditable.Update.t) =>
    Ui_effect.of_sync_fun(
      () =>
        switch (a) {
        | Perform(a) => performed := performed^ @ [a]
        | DebugConsole(_)
        | ContextMenu(_)
        | TAB => ()
        },
      (),
    );
  let cursor =
    CodeEditable.Selection.get_cursor_info(
      ~inject,
      ~selection=(),
      editor("1"),
    );
  cursor.contextual_actions
  |> List.map(~f=NinjaKeys.apply_override(~overrides))
  |> List.filter(~f=(a: ContextualAction.t) =>
       Option.equal(String.equal, a.hotkey, Some(hotkey))
     )
  |> List.iter(~f=(a: ContextualAction.t) =>
       Option.iter(
         a.update_action,
         ~f=Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn,
       )
     );
  performed^;
};

let actions = testable(Fmt.of_to_string(Action.show), Action.equal) |> list;

let default_keys = () => {
  on_os(
    ~is_mac=true,
    () => {
      check(actions, "Cmd+S", [Format(TidySpacing)], press("cmd+s"));
      check(
        actions,
        "Cmd+Shift+S",
        [Format(Reformat)],
        press("cmd+shift+s"),
      );
    },
  );
  on_os(
    ~is_mac=false,
    () => {
      check(actions, "Ctrl+S", [Format(TidySpacing)], press("ctrl+s"));
      check(
        actions,
        "Ctrl+Shift+S",
        [Format(Reformat)],
        press("ctrl+shift+s"),
      );
    },
  );
};

let rebound_keys = () => {
  let overrides = [
    (A.label(TidySpacing), Some("ctrl+j")),
    (A.label(Reformat), Some("ctrl+shift+j")),
  ];
  let press_rebound = press(~overrides);
  check(
    actions,
    "new key",
    [Format(TidySpacing)],
    press_rebound("ctrl+j"),
  );
  check(
    actions,
    "new key",
    [Format(Reformat)],
    press_rebound("ctrl+shift+j"),
  );
  check(actions, "old key", [], press_rebound("ctrl+s"));
  check(actions, "old key", [], press_rebound("ctrl+shift+s"));
  let overrides = [
    (A.label(TidySpacing), None),
    (A.label(Reformat), Some("ctrl+s")),
  ];
  check(
    actions,
    "a key can move from one to the other",
    [Format(Reformat)],
    press(~overrides, "ctrl+s"),
  );
};

/* A key the editor handles itself never reaches the palette's hotkeys, so the
   old key would keep working after a rebinding. */
let editor_leaves_the_keys = () => {
  let model = editor("1");
  let handled = (~sys: Key.sys, ~shift: Key.held, key) =>
    CodeEditable.Selection.handle_key_event(
      ~selection=(),
      model,
      {
        key: D(key),
        code: "KeyS",
        sys,
        shift,
        meta: Poly.equal(sys, Key.Mac) ? Down : Up,
        ctrl: Poly.equal(sys, Key.PC) ? Down : Up,
        alt: Up,
      },
    )
    |> Option.is_some;
  List.iter([Key.Mac, PC], ~f=sys =>
    List.iter([Key.Up, Down], ~f=shift =>
      List.iter(["s", "S"], ~f=key =>
        check(bool, "S is not handled", false, handled(~sys, ~shift, key))
      )
    )
  );
  check(
    bool,
    "a fixed key is handled",
    true,
    handled(~sys=Mac, ~shift=Up, "d"),
  );
};

/* The settings panel's buttons: each names the key that runs its command now,
   and runs that command in the active editor. */
let settings_buttons = () => {
  let buttons = (~overrides) => {
    let sent = ref([]);
    let globals = {
      ...
        Globals.Model.init(
          ~settings={
            ...Settings.Model.init,
            shortcut_overrides: overrides,
          },
          (),
        ),
      inject_global: a =>
        Ui_effect.of_sync_fun(
          () => sent := sent^ @ [Globals.Update.show(a)],
          (),
        ),
    };
    List.filter_map(NutMenu.editing(~globals).s_rows, ~f=row =>
      switch (row) {
      | Action(label, _, effect) =>
        sent := [];
        Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(effect);
        Some((label, sent^));
      | Toggle(_)
      | Choice(_) => None
      }
    );
  };
  let runs = (f: Action.format) => [
    Globals.Update.show(ActiveEditor(Format(f))),
  ];
  let rows = list(pair(string, list(string)));
  check(
    rows,
    "default keys",
    [
      ("Tidy Spacing (Ctrl+S)", runs(TidySpacing)),
      ("Reformat (Ctrl+Shift+S)", runs(Reformat)),
    ],
    buttons(~overrides=[]),
  );
  check(
    rows,
    "a key the user has moved, and one they have removed",
    [
      ("Tidy Spacing (Ctrl+J)", runs(TidySpacing)),
      ("Reformat", runs(Reformat)),
    ],
    buttons(
      ~overrides=[
        (A.label(TidySpacing), Some("ctrl+j")),
        (A.label(Reformat), None),
      ],
    ),
  );
};

let line_breaks = () => {
  let text = "let f = fun x ->\nx+1 in f(1)";
  let after = key =>
    Test_Editing.perform(parse(text), press(key))
    |> Printer.of_zipper(~holes="");
  check(
    string,
    "Ctrl+S keeps the line breaks",
    "let f = fun x ->\n  x + 1 in f(1)",
    after("ctrl+s"),
  );
  check(
    string,
    "Ctrl+Shift+S chooses them",
    "let f = fun x -> x + 1 in\nf(1)",
    after("ctrl+shift+s"),
  );
};

let tests = [
  (
    "FormatShortcuts",
    [
      test_case("the two keys run the two actions", `Quick, default_keys),
      test_case("rebinding moves the key", `Quick, rebound_keys),
      test_case(
        "the code editor does not handle the keys itself",
        `Quick,
        editor_leaves_the_keys,
      ),
      test_case(
        "the settings buttons name the keys and run the actions",
        `Quick,
        settings_buttons,
      ),
      test_case(
        "one keeps the line breaks, the other chooses them",
        `Quick,
        line_breaks,
      ),
    ],
  ),
];
