open Alcotest;
open Util;
module A = Web.ShortcutAction;

/* Keys, as the browser reports them: which action a chord runs on each
   platform, and which characters a key types. */

let on = (sys: Key.sys, f: unit => 'a): 'a => {
  let was = Os.is_mac^;
  Os.is_mac :=
    (
      switch (sys) {
      | Mac => true
      | PC => false
      }
    );
  Exn.protect(~f, ~finally=() => Os.is_mac := was);
};

let sys_name = (sys: Key.sys): string =>
  switch (sys) {
  | Mac => "Mac"
  | PC => "PC"
  };

/* A keydown with the fields of a DOM KeyboardEvent that Hazel reads. */
let keydown =
    (
      ~shift=false,
      ~cmd=false,
      ~ctrl=false,
      ~alt=false,
      ~alt_gr=false,
      ~code="",
      ~key_code=0,
      key: string,
    )
    : Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.keyboardEvent) => {
  open Js_of_ocaml;
  let bool = b => Js.Unsafe.inject(Js.bool(b));
  let string = s => Js.Unsafe.inject(Js.Optdef.return(Js.string(s)));
  let modifier_state = name =>
    Js.bool(alt_gr && String.equal(Js.to_string(name), "AltGraph"));
  let event: Js.t(Dom_html.keyboardEvent) =
    Js.Unsafe.obj([|
      ("key", string(key)),
      ("code", string(code)),
      ("keyCode", Js.Unsafe.inject(key_code)),
      ("shiftKey", bool(shift)),
      ("metaKey", bool(cmd)),
      ("ctrlKey", bool(ctrl)),
      ("altKey", bool(alt)),
      (
        "getModifierState",
        Js.Unsafe.inject(Js.wrap_callback(modifier_state)),
      ),
    |]);
  event;
};

let press =
    (~shift=?, ~cmd=?, ~ctrl=?, ~alt=?, ~alt_gr=?, ~code=?, ~key_code=?, key) => {
  Key.mk(
    KeyDown,
    keydown(~shift?, ~cmd?, ~ctrl?, ~alt?, ~alt_gr?, ~code?, ~key_code?, key),
  );
};

/* A hotkey such as "ctrl+shift+left", pressed */
let press_hotkey = (hotkey: string): Key.t => {
  let parts = String.split(hotkey, ~on='+');
  let held = List.mem(parts, ~equal=String.equal);
  let shift = held("shift");
  let key =
    switch (List.last_exn(parts)) {
    | "left" => "ArrowLeft"
    | "right" => "ArrowRight"
    | "tab" => "Tab"
    | key when shift => String.uppercase(key)
    | key => key
    };
  press(
    ~shift,
    ~cmd=held("cmd"),
    ~ctrl=held("ctrl"),
    ~alt=held("alt"),
    key,
  );
};

/* ---- The keys of the actions ---- */

let key_table: list((A.t, string, string)) = [
  (Probe, "cmd+p", "ctrl+p"),
  (AutoProbe, "ctrl+p", "alt+p"),
  (Fold, "ctrl+f", "alt+f"),
  (Statics, "ctrl+t", "alt+t"),
  (Livelit, "ctrl+l", "alt+l"),
  (ApplyCompletion, "ctrl+m", "alt+m"),
];

let keys_of_actions = () =>
  List.iter(
    ~f=
      ((action, mac, pc)) => {
        let name = A.label(action);
        let key = () => A.hotkey(~overrides=[], action);
        check(option(string), name ++ ", Mac", Some(mac), on(Mac, key));
        check(option(string), name ++ ", PC", Some(pc), on(PC, key));
      },
    key_table,
  );

let on_both = (f: Key.sys => unit) =>
  List.iter(~f=(sys: Key.sys) => on(sys, () => f(sys)), [Key.Mac, PC]);

let one_action_per_key = () =>
  on_both(sys =>
    check(
      option(string),
      "no key runs two actions, " ++ sys_name(sys),
      None,
      List.filter_map(~f=A.default_hotkey, A.all)
      |> List.map(~f=String.lowercase)
      |> List.find_a_dup(~compare=String.compare),
    )
  );

let option_is_for_typing = () =>
  on(Mac, () =>
    check(
      list(string),
      "actions on Option and a character",
      [],
      List.filter_map(~f=A.default_hotkey, A.all)
      |> List.filter(~f=hotkey => {
           let parts = String.split(hotkey, ~on='+');
           List.mem(parts, "alt", ~equal=String.equal)
           && String.length(List.last_exn(parts)) == 1;
         }),
    )
  );

let active_editor = (~overrides, inject) => {
  let globals =
    Web.Globals.Model.init(
      ~settings={
        ...Web.Settings.Model.init,
        shortcut_overrides: overrides,
      },
      (),
    );
  Web.CodeEditable.View.view(
    ~lines=false,
    ~shown=false,
    ~globals,
    ~signal=_ => Ui_effect.Ignore,
    ~edit_mode=
      Editable({
        inject,
        escape: _ => Ui_effect.Ignore,
        take_focus: _ => Ui_effect.Ignore,
        focus: Some(),
      }),
    ~dynamics=Language.Dynamics.Map.empty,
    Web.CodeEditable.Model.mk(
      Haz3lcore.Editor.Model.mk(Haz3lcore.Zipper.init(), ~root=Exp),
    ),
  )
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn;
};

/* The native field sends one Paste for clipboard input and one Insert for typing. */
let native_input = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module Js = Js_of_ocaml.Js;
  let run = (kind, expected) => {
    let actions = ref([]);
    let inject = a =>
      Ui_effect.of_sync_fun(() => actions := [a, ...actions^], ());
    let field =
      H.select_first_exn(
        active_editor(~overrides=[], inject),
        ~selector="textarea.code-editor-input",
      );
    /* H.trigger wraps plain objects in a read-only proxy. The handler
       needs a writable value property to clear the native field. */
    let target = Js.Unsafe.inject(Js.wrap_callback(() => ()));
    Js.Unsafe.set(target, "value", Js.string("  ("));
    Js.Unsafe.set(target, "tagName", Js.string("TEXTAREA"));
    H.trigger(
      field,
      ~event_name="oninput",
      ~extra_fields=[
        ("target", target),
        ("inputType", Js.Unsafe.inject(Js.string(kind))),
      ],
    );
    check(
      string,
      kind ++ " clears the field",
      "",
      Js.to_string(Js.Unsafe.get(target, "value")),
    );
    check(
      list(string),
      kind,
      [Web.CodeEditable.Update.show(expected)],
      List.map(actions^, ~f=Web.CodeEditable.Update.show),
    );
  };
  run("insertText", Perform(Insert("  (")));
  run("insertFromPaste", Perform(Paste("(")));
  run("insertFromPasteAsQuotation", Perform(Paste("(")));
};

/* On macOS, an Option or Shift+Option chord that the user explicitly bound
   in Shortcuts must pass through the code editor to the palette rather than
   inserting the Option-layer character; unbound Option chords still type. */
let option_shortcuts_beat_typing = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module Js = Js_of_ocaml.Js;
  let fire = (~overrides, ~projector=false, ~shift=false, ~code, key) => {
    let performed = ref([]);
    let inject = (a: Web.CodeEditable.Update.t) =>
      Ui_effect.of_sync_fun(
        () => performed := performed^ @ [Web.CodeEditable.Update.show(a)],
        (),
      );
    let editor = active_editor(~overrides, inject);
    let stopped = ref(false);
    let prevented = ref(false);
    let bool = b => Js.Unsafe.inject(Js.bool(b));
    let string = s => Js.Unsafe.inject(Js.string(s));
    let sets = r => Js.Unsafe.inject(Js.wrap_callback(() => r := true));
    H.trigger(
      editor,
      ~event_name="onkeydown",
      ~extra_fields=[
        ("key", string(key)),
        ("code", string(code)),
        ("keyCode", Js.Unsafe.inject(0)),
        ("ctrlKey", bool(false)),
        ("shiftKey", bool(shift)),
        ("altKey", bool(true)),
        ("metaKey", bool(false)),
        (
          "target",
          projector
            ? Js.Unsafe.obj([|
                (
                  "closest",
                  Js.Unsafe.inject(
                    Js.wrap_callback(sel =>
                      String.is_substring(
                        Js.to_string(sel),
                        ~substring=".text-projector-input",
                      )
                        ? Js.some(Js.Unsafe.obj([||])) : Js.null
                    ),
                  ),
                ),
              |])
            : Test_PaletteHotkeys.target(~in_probe=false),
        ),
        ("stopPropagation", sets(stopped)),
        ("preventDefault", sets(prevented)),
      ],
    );
    (performed^, stopped^, prevented^);
  };
  let result = triple(list(string), bool, bool);
  let passes = ([], false, false);
  let inserts = ch => (
    [Web.CodeEditable.Update.show(Perform(Insert(ch)))],
    true,
    true,
  );
  let overrides = [
    (A.label(Fold), Some("alt+f")),
    (A.label(Statics), Some("alt+shift+t")),
    (A.label(Livelit), Some("alt+5")),
  ];
  on(
    Mac,
    () => {
      check(
        result,
        "projector types its own text",
        passes,
        fire(~projector=true, ~overrides=[], ~code="KeyF", {js|ƒ|js}),
      );
      check(
        result,
        "bound Option+F reaches palette",
        passes,
        fire(~overrides, ~code="KeyF", {js|ƒ|js}),
      );
      check(
        result,
        "bound Shift+Option+T reaches palette",
        passes,
        fire(~overrides, ~shift=true, ~code="KeyT", {js|ˇ|js}),
      );
      check(
        result,
        "bound Option+5 reaches palette",
        passes,
        fire(~overrides, ~code="Digit5", {js|∞|js}),
      );
      check(
        result,
        "Shift+Option+F still types when only Option+F is bound",
        inserts({js|Ï|js}),
        fire(~overrides, ~shift=true, ~code="KeyF", {js|Ï|js}),
      );
      check(
        result,
        "Option+T still types when only Shift+Option+T is bound",
        inserts({js|†|js}),
        fire(~overrides, ~code="KeyT", {js|†|js}),
      );
      check(
        result,
        "unbound Option+P still types",
        inserts({js|π|js}),
        fire(~overrides, ~code="KeyP", {js|π|js}),
      );
      check(
        result,
        "Option+F types when no override binds it",
        inserts({js|ƒ|js}),
        fire(~overrides=[], ~code="KeyF", {js|ƒ|js}),
      );
    },
  );
};

/* Record a browser event through the widget and read the binding it writes. */
let record_key =
    (
      ~decode=A.S.string_of_binding,
      ~key_code=0,
      ~alt,
      ~shift=false,
      ~cmd=false,
      ~ctrl=false,
      ~code,
      key,
    ) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module Js = Js_of_ocaml.Js;
  module P = Haz3lcore.KeybindingProj.M;

  let initial = A.S.Unbound;
  let syntax_exp = A.S.exp_of_binding(initial);
  let syntax =
    List.hd_exn(
      Haz3lcore.ProjectorInfo.utility_shown.exp_to_seg(
        ~inline=true,
        syntax_exp,
      ),
    );
  let id = Haz3lcore.Id.mk();
  let info =
    Haz3lcore.ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=true,
      Haz3lcore.ProjectorCore.mk(~id, Keybinding, syntax, ""),
      ~sample_focus=Language.Sample.Focus.init,
      ~statics=Language.Statics.Map.empty,
      ~dynamics=Id.Map.empty,
      ~elaborated=None,
    );
  let model = ref(Option.value_exn(P.init(Exp(syntax_exp))));
  let written = ref(None);
  let local = a =>
    Ui_effect.of_sync_fun(() => model := P.update(model^, info, a), ());
  let parent = (a: Haz3lcore.ProjectorBase.external_action) =>
    Ui_effect.of_sync_fun(
      () =>
        switch (a) {
        | SetSyntax(seg) =>
          switch (info.utility.seg_to_term(seg)) {
          | Some(Exp(e)) => written := A.S.binding_of_exp(e)
          | Some(_)
          | None => ()
          }
        | Remove
        | SampleFocus(_)
        | Probe(_)
        | Escape(_)
        | EscapeToLineEnd(_)
        | JoinTextLines(_)
        | FocusById(_) => ()
        },
      (),
    );
  let render = () =>
    P.view({
      model: model^,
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
          _,
        ) => Virtual_dom.Vdom.Node.none,
      status: {
        kind: Keybinding,
        sort: Exp,
        editor_active: true,
        indication: None,
        selected: false,
        error: false,
        warning: false,
      },
      core_settings: Language.CoreSettings.on,
      view_typ: ProjectorStubs.view_typ,
    }).
      inline
    |> H.unsafe_convert_exn
    |> H.select_first_exn(~selector="input.keybinding-capture");
  let bool = b => Js.Unsafe.inject(Js.bool(b));
  let string = s => Js.Unsafe.inject(Js.string(s));
  let noop = Js.Unsafe.inject(Js.wrap_callback(() => ()));
  let no_alt_gr = Js.Unsafe.inject(Js.wrap_callback(_ => Js._false));
  H.trigger(
    render(),
    ~event_name="onfocus",
    ~extra_fields=[("stopPropagation", noop)],
  );
  H.trigger(
    render(),
    ~event_name="onkeydown",
    ~extra_fields=[
      ("key", string(key)),
      ("code", string(code)),
      ("keyCode", Js.Unsafe.inject(key_code)),
      ("ctrlKey", bool(ctrl)),
      ("shiftKey", bool(shift)),
      ("altKey", bool(alt)),
      ("metaKey", bool(cmd)),
      ("getModifierState", no_alt_gr),
      ("stopPropagation", noop),
      ("preventDefault", noop),
    ],
  );
  H.trigger(
    render(),
    ~event_name="onblur",
    ~extra_fields=[("stopPropagation", noop)],
  );
  Option.bind(written^, ~f=decode);
};

let keybinding_proj_records_mac_option_base_key = () => {
  let record = record_key(~alt=true);
  on(
    Mac,
    () => {
      check(
        option(string),
        "Option+F records alt+f",
        Some("alt+f"),
        record(~code="KeyF", {js|ƒ|js}),
      );
      check(
        option(string),
        "Shift+Option+T records alt+shift+t",
        Some("alt+shift+t"),
        record(~shift=true, ~code="KeyT", {js|ˇ|js}),
      );
      check(
        option(string),
        "Option+5 records alt+5",
        Some("alt+5"),
        record(~code="Digit5", {js|∞|js}),
      );
      check(
        option(string),
        "Option+Space records alt+space",
        Some("alt+space"),
        record(~code="Space", "\xc2\xa0"),
      );
      check(
        option(string),
        "Option+E dead key records alt+e",
        Some("alt+e"),
        record(~code="KeyE", "Dead"),
      );
      check(
        option(string),
        "Cmd+Option+F records cmd+alt+f",
        Some("cmd+alt+f"),
        record(~cmd=true, ~code="KeyF", {js|ƒ|js}),
      );
      check(
        option(string),
        "Option+ArrowLeft records alt+left",
        Some("alt+left"),
        record(~code="ArrowLeft", "ArrowLeft"),
      );
    },
  );
};

let old_keys = () => {
  let free = (name, key) => {
    check(
      bool,
      name ++ " in the editor",
      true,
      Option.is_none(Web.Keyboard.handle_key_event(key)),
    );
    check(
      bool,
      name ++ " on the page",
      true,
      Option.is_none(Web.Page.View.page_action(key)),
    );
  };
  let unbound = hotkey =>
    check(
      list(string),
      "actions on " ++ hotkey,
      [],
      A.all
      |> List.filter(~f=a =>
           Option.equal(String.equal, A.default_hotkey(a), Some(hotkey))
         )
      |> List.map(~f=A.label),
    );
  on(
    Mac,
    () => {
      free("Cmd+E", press(~cmd=true, "e"));
      unbound("cmd+e");
    },
  );
  on(
    PC,
    () => {
      free("Ctrl+E", press(~ctrl=true, "e"));
      free("Ctrl+Shift+E", press(~ctrl=true, ~shift=true, "E"));
      unbound("ctrl+e");
      unbound("ctrl+shift+e");
    },
  );
};

let labels = () => {
  let label = (~overrides=[], a) => A.key_label(~overrides, a);
  on(
    Mac,
    () => {
      check(option(string), "Probe, Mac", Some({js|⌘P|js}), label(Probe));
      check(
        option(string),
        "Auto Probe, Mac",
        Some({js|⌃P|js}),
        label(AutoProbe),
      );
      let plus = A.S.string_of_binding(Bound([Meta, Shift], "+"));
      check(
        option(string),
        "literal plus with modifiers, Mac",
        Some({js|⌘⇧+|js}),
        label(~overrides=[("Probe", plus)], Probe),
      );
      check(
        option(string),
        "bare literal plus, Mac",
        Some("+"),
        label(
          ~overrides=[("Probe", A.S.string_of_binding(Bound([], "+")))],
          Probe,
        ),
      );
    },
  );
  on(
    PC,
    () => {
      check(option(string), "Probe, PC", Some("Ctrl+P"), label(Probe));
      check(
        option(string),
        "Auto Probe, PC",
        Some("Alt+P"),
        label(AutoProbe),
      );
      check(
        option(string),
        "Definition",
        Some("F12"),
        label(GoToDefinition),
      );
      check(
        option(string),
        "the user's own key",
        Some("Ctrl+Shift+U"),
        label(~overrides=[("Probe", Some("ctrl+shift+u"))], Probe),
      );
      check(
        option(string),
        "a key the user removed",
        None,
        label(~overrides=[("Probe", None)], Probe),
      );
      let plus = A.S.string_of_binding(Bound([Meta, Shift], "+"));
      check(
        option(string),
        "literal plus with modifiers, PC",
        Some("Ctrl+Shift++"),
        label(~overrides=[("Probe", plus)], Probe),
      );
      check(
        option(string),
        "bare literal plus, PC",
        Some("+"),
        label(
          ~overrides=[("Probe", A.S.string_of_binding(Bound([], "+")))],
          Probe,
        ),
      );
    },
  );
};

/* ---- The page ---- */

let page_keys = () => {
  let is = (name, expected: option(Web.Page.Update.t), key) =>
    check(
      option(string),
      name,
      Option.map(~f=Web.Page.Update.show, expected),
      Option.map(~f=Web.Page.Update.show, Web.Page.View.page_action(key)),
    );
  on(
    PC,
    () => {
      is("Shift+F7", Some(Benchmark(Start)), press(~shift=true, "F7"));
      is("Ctrl+P", None, press(~ctrl=true, "p"));
    },
  );
  on(Mac, () => {is("Cmd+P", None, press(~cmd=true, "p"))});
};

/* Whether Cmd/Ctrl+P is kept from the browser, by the page's handler for the
   whole window, wherever the focus is and whatever cell is selected */
/* What the palette runs for its key, with the caret in the editor */
let page_actions = () => {
  open Virtual_dom.Vdom;
  let model = Test_Undo.mk_model().current;
  let ran = ref([]);
  let cursor =
    Web.Page.Selection.get_cursor_info(
      ~inject=a => Effect.of_sync_fun(() => ran := [a, ...ran^], ()),
      ~selection=model.selection,
      model,
    );
  (cursor.contextual_actions, ran);
};

let run_from_page = (action: A.t): list(Web.Page.Update.t) => {
  let (actions, ran) = page_actions();
  List.filter(actions, ~f=(c: Web.ContextualAction.t) =>
    Poly.equal(c.id, action)
  )
  |> List.filter_map(~f=(c: Web.ContextualAction.t) => c.update_action)
  |> List.iter(~f=Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn);
  ran^;
};

let page_offers_actions = () => {
  check(
    list(string),
    "Apply Completion accepts all",
    [
      Web.Page.Update.show(
        Editors(
          Scratch(CellAction(MainEditor(Perform(ApplyCompletion(All))))),
        ),
      ),
    ],
    List.map(~f=Web.Page.Update.show, run_from_page(ApplyCompletion)),
  );
  check(
    list(string),
    "Auto Probe toggles the mode",
    [Web.Page.Update.show(Globals(Set(AutoprobeMode)))],
    List.map(~f=Web.Page.Update.show, run_from_page(AutoProbe)),
  );
  List.iter(
    ~f=
      ((action, _, _)) =>
        check(
          int,
          A.label(action) ++ " runs one update",
          1,
          List.length(run_from_page(action)),
        ),
    key_table,
  );
};

/* ---- Characters ---- */

let types = (name: string, key: Key.t): option(string) =>
  switch (Web.Keyboard.handle_key_event(key)) {
  | Some(Insert(s)) => Some(s)
  | Some(_) => fail(name ++ " runs an action")
  | None => None
  };

let typed = (sys, layout, press, keys) =>
  on(sys, () =>
    List.iter(
      ~f=
        ((shift, char)) => {
          let name = layout ++ (shift ? ", Shift: " : ": ") ++ char;
          check(
            option(string),
            name,
            Some(char),
            types(name, press(~shift, char)),
          );
        },
      keys,
    )
  );

let option_types = () => {
  let option = (~shift, char) => press(~shift, ~alt=true, char);
  /* The last five are Option+P, F, T, L and M, four of them once shortcuts */
  typed(
    Mac,
    "US Mac",
    option,
    [
      (false, {js|≤|js}),
      (true, {js|∏|js}),
      (true, {js|±|js}),
      (false, {js|π|js}),
      (false, {js|ƒ|js}),
      (false, {js|†|js}),
      (false, {js|¬|js}),
      (false, {js|µ|js}),
    ],
  );
  typed(Mac, "UK Mac", option, [(false, "#"), (false, {js|€|js})]);
  typed(
    Mac,
    "German Mac",
    option,
    [
      (false, "["),
      (false, "]"),
      (false, "{"),
      (false, "}"),
      (false, "|"),
      (true, "\\"),
      (false, "@"),
    ],
  );
};

let alt_gr_types = () => {
  let windows = (~shift, char) =>
    press(~shift, ~ctrl=true, ~alt=true, ~alt_gr=true, char);
  let linux = (~shift, char) => press(~shift, ~alt_gr=true, char);
  let german = [
    (false, "["),
    (false, "]"),
    (false, "{"),
    (false, "}"),
    (false, "|"),
    (false, "\\"),
    (false, "@"),
    (false, {js|µ|js}),
  ];
  typed(PC, "German Windows", windows, german);
  typed(PC, "German Linux", linux, german @ [(true, {js|Ω|js})]);
  typed(
    PC,
    "UK Windows",
    windows,
    [(false, {js|€|js}), (true, {js|É|js})],
  );
  typed(PC, "UK Linux", linux, [(false, {js|€|js}), (true, {js|É|js})]);
};

let not_typed = () => {
  let nothing = (name, key) =>
    check(option(string), name, None, types(name, key));
  on(
    PC,
    () => {
      /* A US layout has no AltGr: both Alt keys are Alt */
      nothing("Alt+X", press(~alt=true, "x"));
      nothing("Alt+Shift+X", press(~alt=true, ~shift=true, "X"));
      nothing("Ctrl+Alt+X", press(~ctrl=true, ~alt=true, "x"));
      nothing("Ctrl+X", press(~ctrl=true, "x"));
    },
  );
  on(
    Mac,
    () => {
      nothing("Control+Option+P", press(~ctrl=true, ~alt=true, "p"));
      nothing("Cmd+Option+P", press(~cmd=true, ~alt=true, {js|π|js}));
      nothing("Option+E, a dead key", press(~alt=true, "Dead"));
      nothing("Option", press(~alt=true, "Alt"));
    },
  );
};

/* The moves and deletions on Option/Alt are not characters */
let option_still_moves = () =>
  on_both(sys => {
    let does = (name, expected: Haz3lcore.Action.t, key) =>
      check(
        option(string),
        name ++ ", " ++ sys_name(sys),
        Some(Haz3lcore.Action.show(expected)),
        Web.Keyboard.handle_key_event(key)
        |> Option.map(~f=Haz3lcore.Action.show),
      );
    does(
      "Left",
      Move(Local(Left, ByToken)),
      press(~alt=true, "ArrowLeft"),
    );
    does(
      "Backspace",
      Destruct(Local(Left, ByToken)),
      press(~alt=true, "Backspace"),
    );
    does(
      "Delete",
      Destruct(Local(Right, ByToken)),
      press(~alt=true, "Delete"),
    );
    does(
      "Shift+Right",
      Select(Resize(Local(Right, BySmart))),
      press(~alt=true, ~shift=true, "ArrowRight"),
    );
  });

/* ---- What Hazel makes of the characters ---- */

let type_in = (chars: string): Haz3lcore.Zipper.t =>
  Test_Editing.perform(
    Haz3lcore.Zipper.init(),
    Unicode.to_list(chars) |> List.map(~f=c => Haz3lcore.Action.Insert(c)),
  );

let print = (z: Haz3lcore.Zipper.t): string =>
  Haz3lcore.Printer.of_segment(
    ~holes="?",
    ~refractors=[],
    Haz3lcore.Zipper.zip(z),
  );

/* Typed character by character, a program prints as it was typed, also after
   it is saved and loaded. */
let survives = (program: string) => {
  let z = type_in(program);
  check(string, "printed", program, print(z));
  check(
    string,
    "saved and loaded",
    program,
    Haz3lcore.PersistentZipper.(persist(z) |> unpersist(~root=Exp)) |> print,
  );
};

/* The characters of a US Mac's Option layer that are names in Hazel, alone
   or in a name: letters, and also most of the symbols */
let names = () => {
  survives({js|let π = 1 in π|js});
  List.iter(
    ~f=
      name => {
        check(bool, name ++ " is a name", true, Language.Token.is_var(name));
        survives(name);
      },
    [
      {js|π|js},
      {js|µ|js},
      {js|ß|js},
      {js|å|js},
      {js|ƒ|js},
      {js|∂|js},
      {js|∑|js},
      {js|√|js},
      {js|¬|js},
      {js|†|js},
      {js|≤|js},
      {js|÷|js},
      {js|€|js},
      {js|π_2|js},
    ],
  );
};

let not_names = () => {
  let is_name = c => Language.Token.is_var(c) || Language.Token.is_ctr(c);
  List.iter(
    ~f=c => check(bool, c ++ " is not a name", false, is_name(c)),
    /* An operator, though no form uses it yet; the mark of a hole; and what
       Option+Space types, a no-break space */
    [{js|≠|js}, {js|¿|js}, "\xc2\xa0"],
  );
  survives({js|1 ≠ 2|js});
  check(
    bool,
    {js|Ω is a constructor|js},
    true,
    Language.Token.is_ctr({js|Ω|js}),
  );
};

let option_space = () =>
  on(
    Mac,
    () => {
      let insert = (source, expected) => {
        let model =
          Web.CodeEditable.Model.mk(
            Haz3lcore.Editor.Model.mk(
              Test_Editing.parse_zipper(source),
              ~root=Exp,
            ),
          );
        switch (
          Web.CodeEditable.View.dispatch_key(
            model,
            press(~alt=true, ~code="Space", "\xc2\xa0"),
          )
        ) {
        | Action(Perform(Insert(s))) => check(string, source, expected, s)
        /* Only Insert supplies a space to compare. */
        | _ => fail("Option+Space did not insert at " ++ source)
        };
      };
      insert("1¦", " ");
      insert({|"a¦b"|}, "\xc2\xa0");
    },
  );

/* Run the installed hotkeys-js on a document with just the two event
   phases, loading the same binding code as the page. */
let browser = () => {
  Test_BrowserCheck.(
    run_prebundle(
      {|
    var window = {addEventListener() {}}, module = {}, exports = {};
    var down = [];
    var document = {addEventListener(name, fn, capture) {
      if (name === "keydown") capture ? down.unshift(fn) : down.push(fn);
    }};
    |}
      ++ read_file(repo_path("node_modules/hotkeys-js/dist/hotkeys.js"))
      ++ {|
    var hotkeys = module.exports, Algebrite = {};
    class Base { update() {} }
    class NinjaKeys extends Base { _flattern(data) { return data; } }
    |}
      ++ marker
      ++ {|
    const palette = new NinjaKeys();
    return function(data, key, ctrlKey, metaKey, altKey, shiftKey, field, keyCode) {
      palette.data = data;
      palette.update(new Map([["data", null]]));
      const special = {".":190, "/":191, "[":219, "]":221, "ƒ":70, Enter:13, ArrowLeft:37, ArrowRight:39, Tab:9, F7:118, F12:123};
      keyCode = keyCode || special[key] || key.toUpperCase().charCodeAt(0);
      const area = field === "chat-message-input" || field === "text-projector-input";
      const target = {tagName:field ? (area ? "TEXTAREA" : "INPUT") : "DIV",
        type:"text", id:field, closest(selector) {
          return field === "text-projector-input" && selector.includes(".text-projector-input")
            ? this : null;
        }};
      let prevented = false;
      const event = {type:"keydown", target, key, keyCode, ctrlKey, metaKey,
        altKey, shiftKey, preventDefault() { prevented = true; }, stopPropagation() {}};
      down.forEach(fn => fn(event));
      return prevented;
    };
  |},
    )
  );
};

/* An editor or page action consumes the key before the document sees it. */
let dispatch =
    (
      ~prevented=true,
      ~overrides=[],
      ~event=?,
      ~key_code=0,
      send,
      data,
      hotkey,
    ) => {
  module C = Web.CodeEditable;
  module J = Js_of_ocaml.Js;
  let model =
    C.Model.mk(
      Haz3lcore.Editor.Model.mk(Haz3lcore.Zipper.init(), ~root=Exp),
    );
  let key = Option.value(event, ~default=press_hotkey(hotkey));
  let held = h => J.Unsafe.inject(J.bool(Poly.equal(h, Key.Down)));
  switch (
    C.View.dispatch_key(~overrides, model, key),
    Web.Page.View.page_action(key),
    key.key,
  ) {
  | (Ignore, None, D(name)) =>
    let actual: J.t(bool) =
      J.Unsafe.fun_call(
        send,
        [|
          data,
          J.Unsafe.inject(J.string(name)),
          held(key.ctrl),
          held(key.meta),
          held(key.alt),
          held(key.shift),
          J.Unsafe.inject(J.undefined),
          J.Unsafe.inject(key_code),
        |],
      );
    check(
      bool,
      hotkey ++ " prevents the browser default",
      prevented,
      J.to_bool(actual),
    );
  /* Only an unhandled keydown can reach the palette. */
  | _ => fail(hotkey ++ " intercepted before palette dispatch")
  };
};

/* Every default chord must produce exactly its command's page update. */
let reaches_action =
    (
      ~overrides=[],
      ~event=?,
      ~key_code=0,
      send,
      sys,
      (actions, ran),
      action,
      hotkey,
    ) => {
  let data = Web.NinjaKeys.data(~overrides, actions);
  let name = sys_name(sys) ++ " " ++ hotkey ++ " runs " ++ A.label(action);
  let updates = () => List.map(ran^, ~f=Web.Page.Update.show);
  ran := [];
  List.iter(actions, ~f=(c: Web.ContextualAction.t) =>
    if (Poly.equal(c.id, action)) {
      Option.iter(
        c.update_action,
        ~f=Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn,
      );
    }
  );
  let expected = updates();
  check(int, name, 1, List.length(expected));
  ran := [];
  dispatch(~overrides, ~event?, ~key_code, send, data, hotkey);
  check(list(string), name, expected, updates());
};

/* A configured command owns shifted punctuation on both platforms. */
let shifted_bindings = () =>
  on_both(sys =>
    List.iter(
      [".", "/", "[", "]"],
      ~f=key => {
        let hotkey = A.S.string_of_chord([Meta, Shift], key);
        let overrides = [(A.label(Fold), Some(hotkey))];
        reaches_action(
          ~overrides,
          browser(),
          sys,
          page_actions(),
          Fold,
          hotkey,
        );
      },
    )
  );

/* A binding on the US name of an AZERTY key leaves the editor command alone. */
let shifted_azerty = () =>
  on(
    PC,
    () => {
      module C = Web.CodeEditable;
      let model =
        C.Model.mk(
          Haz3lcore.Editor.Model.mk(Haz3lcore.Zipper.init(), ~root=Exp),
        );
      let dispatch = (binding, code, key, key_code) =>
        C.View.dispatch_key(
          ~overrides=[(A.label(Probe), Some(binding))],
          model,
          press(~ctrl=true, ~shift=true, ~code, ~key_code, key),
        );
      switch (dispatch("ctrl+shift+.", "Period", "/", 191)) {
      | Action(Perform(ToggleLineComment)) => ()
      /* Only the comment command handles this slash. */
      | _ => fail("Ctrl+Shift+/ should toggle a line comment")
      };
      switch (dispatch("ctrl+shift+,", "Comma", ".", 190)) {
      | Action(ContextMenu(Open)) => ()
      /* Only opening the menu handles this period. */
      | _ => fail("Ctrl+Shift+. should open the context menu")
      };
    },
  );

let recorded_punctuation = () =>
  on_both(sys => {
    let cmd = Poly.equal(sys, Key.Mac);
    List.iter(
      [
        ("BracketLeft", "{", 219),
        ("BracketRight", "}", 221),
        ("Slash", "?", 191),
        ("Period", ">", 190),
        /* On French Windows AZERTY the physical Comma key sends a period. */
        ("Comma", ".", 190),
      ],
      ~f=((code, key, key_code)) => {
        let binding =
          record_key(
            ~key_code,
            ~shift=true,
            ~cmd,
            ~ctrl=!cmd,
            ~alt=false,
            ~code,
            key,
          );
        reaches_action(
          ~overrides=[(A.label(Probe), binding)],
          ~key_code,
          ~event=press(~shift=true, ~cmd, ~ctrl=!cmd, ~code, ~key_code, key),
          browser(),
          sys,
          page_actions(),
          Probe,
          Option.value_exn(binding),
        );
      },
    );
  });

/* The first explicit binding wins for every spelling of the same physical chord. */
let equivalent_bindings = () =>
  on(
    PC,
    () => {
      let bind = (a, mods, key) => (
        A.label(a),
        A.S.string_of_binding(Bound(mods, key)),
      );
      let overrides = [
        bind(Statics, [Meta2, Ctrl], "J"),
        bind(Fold, [Meta, Alt], "j"),
      ];
      let first_wins = overrides => {
        check(int, "one conflict", 1, List.length(A.conflicts(~overrides)));
        reaches_action(
          ~overrides,
          browser(),
          PC,
          page_actions(),
          Statics,
          "ctrl+alt+j",
        );
      };
      first_wins(overrides);
      first_wins([
        (A.label(Statics), Some("alt+ctrl+J")),
        (A.label(Fold), Some("ctrl+alt+j")),
      ]);
      check(
        string,
        "one cap per physical modifier",
        "ctrl+alt+j",
        A.S.string_of_chord([Alt, Meta, Ctrl, Meta2], "j"),
      );
    },
  );

/* Every default reaches one command, on both systems. */
let default_dispatch = () =>
  on_both(sys => {
    let send = browser();
    let page = page_actions();
    List.iter(A.all, ~f=a =>
      Option.iter(
        A.default_hotkey(a),
        ~f=reaches_action(send, sys, page, a),
      )
    );
  });

let recorded_option_runs = () =>
  on(Mac, () => {
    List.iter(
      [
        ("KeyF", {js|ƒ|js}, 70),
        ("KeyQ", {js|æ|js}, 65),
        ("Semicolon", {js|µ|js}, 77),
      ],
      ~f=((code, key, key_code)) => {
        let binding = record_key(~alt=true, ~code, ~key_code, key);
        reaches_action(
          ~overrides=[(A.label(Fold), binding)],
          ~event=press(~alt=true, ~code, ~key_code, key),
          ~key_code,
          browser(),
          Mac,
          page_actions(),
          Fold,
          Option.value_exn(binding),
        );
      },
    )
  });

let print_without_command = () =>
  on_both(sys => {
    let key = Poly.equal(sys, Key.Mac) ? "cmd+p" : "ctrl+p";
    let send = browser();
    let (actions, ran) = page_actions();
    reaches_action(send, sys, (actions, ran), Probe, key);
    ran := [];
    dispatch(~prevented=false, send, Web.NinjaKeys.data([]), key);
    let overrides = [(A.label(Probe), None)];
    dispatch(
      ~prevented=false,
      ~overrides,
      send,
      Web.NinjaKeys.data(~overrides, actions),
      key,
    );
    check(int, "no Probe", 0, List.length(ran^));
  });

let alias_collision = () =>
  on(
    PC,
    () => {
      let overrides = [
        (A.label(Statics), Some("ctrl+return")),
        (A.label(Fold), Some("ctrl+enter")),
      ];
      reaches_action(
        ~overrides,
        ~event=press(~ctrl=true, "Enter"),
        browser(),
        PC,
        page_actions(),
        Statics,
        "ctrl+enter",
      );
      check(
        int,
        "one Enter conflict",
        1,
        List.length(A.conflicts(~overrides)),
      );
      List.iter(
        [
          ("esc", "escape"),
          ("del", "delete"),
          ("ins", "insert"),
          ("⇪", "capslock"),
        ],
        ~f=((alias, key)) =>
        check(
          bool,
          alias,
          true,
          A.S.equal_chord("alt+" ++ alias, "alt+" ++ key),
        )
      );
    },
  );

let redo_alias = () =>
  on(
    PC,
    () => {
      let send = browser();
      reaches_action(send, PC, page_actions(), Redo, "ctrl+y");
      reaches_action(
        ~overrides=[("Fold", Some("ctrl+y"))],
        send,
        PC,
        page_actions(),
        Fold,
        "ctrl+y",
      );
    },
  );

/* Commands in the editor must leave the same letters alone in fields. */
let field_keys = () =>
  on_both(sys => {
    module J = Js_of_ocaml.Js;
    let send = browser();
    let (actions, ran) = page_actions();
    let data = Web.NinjaKeys.data(actions);
    let mac = Poly.equal(sys, Key.Mac);
    let bool = b => J.Unsafe.inject(J.bool(b));
    let text = s => J.Unsafe.inject(J.string(s));
    let check_field = (field, ~probe) =>
      List.iter(
        probe ? ["p"] : ["p", "f", "t", "l", "m"],
        ~f=letter => {
          let name = sys_name(sys) ++ " " ++ field ++ " " ++ letter;
          ran := [];
          let prevented =
            J.Unsafe.fun_call(
              send,
              [|
                data,
                text(letter),
                bool(probe ? !mac : mac),
                bool(probe && mac),
                bool(!probe && !mac),
                bool(false),
                text(field),
              |],
            );
          check(
            Alcotest.bool,
            name ++ " default",
            false,
            J.to_bool(prevented),
          );
          check(int, name ++ " updates", 0, List.length(ran^));
        },
      );
    List.iter(
      [
        "input",
        "chat-message-input",
        "text-projector-input",
        "title-input-box",
      ],
      ~f=field => {
        check_field(field, ~probe=false);
        check_field(field, ~probe=true);
      },
    );
  });

let tests = [
  (
    "Keyboard.Keys",
    [
      test_case(
        "native input distinguishes paste from typing",
        `Quick,
        native_input,
      ),
      test_case(
        "shifted bindings precede editor aliases",
        `Quick,
        shifted_bindings,
      ),
      test_case(
        "equivalent modifiers share one owner",
        `Quick,
        equivalent_bindings,
      ),
      test_case("the keys of the actions", `Quick, keys_of_actions),
      test_case("every default reaches its action", `Quick, default_dispatch),
      test_case(
        "AZERTY editor commands survive unrelated bindings",
        `Quick,
        shifted_azerty,
      ),
      test_case(
        "recorded Option chords run Fold",
        `Quick,
        recorded_option_runs,
      ),
      test_case(
        "recorded shifted punctuation runs Probe",
        `Quick,
        recorded_punctuation,
      ),
      test_case("Ctrl+Y redoes unless assigned", `Quick, redo_alias),
      test_case("fields keep their letter shortcuts", `Quick, field_keys),
      test_case("one action per key", `Quick, one_action_per_key),
      test_case("Option is for typing", `Quick, option_is_for_typing),
      test_case("print without a command", `Quick, print_without_command),
      test_case(
        "one event with two hotkeys-js spellings",
        `Quick,
        alias_collision,
      ),
      test_case("PC Alt records Meta2", `Quick, () =>
        on(PC, () =>
          check(
            option(string),
            "PC Alt becomes Mac Control",
            Some("ctrl+f"),
            record_key(
              ~alt=true,
              ~decode=b => on(Mac, () => A.S.string_of_binding(b)),
              ~code="KeyF",
              "f",
            ),
          )
        )
      ),
      test_case("one explicit key beats an absent default", `Quick, () =>
        on(PC, () =>
          reaches_action(
            ~overrides=[(A.label(Fold), Some("alt+p"))],
            browser(),
            PC,
            page_actions(),
            Fold,
            "alt+p",
          )
        )
      ),
      test_case("two explicit rows run only the first", `Quick, () =>
        on(
          PC,
          () => {
            let overrides = [
              (A.label(Fold), Some("alt+j")),
              (A.label(Statics), Some("alt+j")),
            ];
            check(
              list(string),
              "report conflict",
              ["Alt+J runs Fold. Choose another key for Statics."],
              A.conflicts(~overrides),
            );
            reaches_action(
              ~overrides,
              browser(),
              PC,
              page_actions(),
              Fold,
              "alt+j",
            );
          },
        )
      ),
      test_case("clearing Pretty Print frees lowercase s", `Quick, () =>
        on_both(sys => {
          let mac = Poly.equal(sys, Key.Mac);
          let key =
            press(~cmd=mac, ~ctrl=!mac, ~shift=true, ~code="KeyS", "s");
          check(
            bool,
            "free",
            true,
            Option.is_none(
              Web.Keyboard.handle_key_event(
                ~overrides=[(A.label(PrettyPrint), None)],
                key,
              ),
            ),
          );
        })
      ),
      test_case(
        "configured Option shortcuts beat character insertion",
        `Quick,
        option_shortcuts_beat_typing,
      ),
      test_case(
        "recording macOS Option shortcuts stores base key names",
        `Quick,
        keybinding_proj_records_mac_option_base_key,
      ),
      test_case("the old keys do nothing", `Quick, old_keys),
      test_case("labels", `Quick, labels),
      test_case("the page's own keys", `Quick, page_keys),
      test_case("the page offers the actions", `Quick, page_offers_actions),
    ],
  ),
  (
    "Keyboard.Characters",
    [
      test_case(
        "Option+Space distinguishes code and strings",
        `Quick,
        option_space,
      ),
      test_case("Option types", `Quick, option_types),
      test_case("AltGr types", `Quick, alt_gr_types),
      test_case("what does not type", `Quick, not_typed),
      test_case("Option still moves", `Quick, option_still_moves),
      test_case("characters that are names", `Quick, names),
      test_case("characters that are not names", `Quick, not_names),
    ],
  ),
];
