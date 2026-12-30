open Alcotest;
open Haz3lcore;
module A = Web.ShortcutAction;
module H = Virtual_dom_test_helpers.Node_helpers;
module Js = Js_of_ocaml.Js;

/* Keys pressed while a probe has the focus. The probe takes its own and
   leaves the rest to the page; the editor around it ignores them all; and the
   palette runs an action there only if it makes sense there. */

type outcome = {
  stopped: bool,
  prevented: bool,
};
let outcome =
  testable(
    (fmt, { stopped, prevented }) =>
      Format.fprintf(fmt, "stopped %b, prevented %b", stopped, prevented),
    Poly.equal,
  );
let taken = {
  stopped: true,
  prevented: true,
};
let left = {
  stopped: false,
  prevented: false,
};

/* A keydown on [node], and what its handler did with the event */
let press =
    (
      ~ctrl=false,
      ~meta=false,
      ~shift=false,
      ~alt=false,
      ~in_probe=true,
      node,
      key,
    )
    : outcome => {
  let stopped = ref(false);
  let prevented = ref(false);
  let bool = b => Js.Unsafe.inject(Js.bool(b));
  let string = s => Js.Unsafe.inject(Js.string(s));
  let sets = r => Js.Unsafe.inject(Js.wrap_callback(() => r := true));
  H.trigger(
    node,
    ~event_name="onkeydown",
    ~extra_fields=[
      ("key", string(key)),
      ("code", string("")),
      ("ctrlKey", bool(ctrl)),
      ("shiftKey", bool(shift)),
      ("altKey", bool(alt)),
      ("metaKey", bool(meta)),
      ("target", Test_PaletteHotkeys.target(~in_probe)),
      ("stopPropagation", sets(stopped)),
      ("preventDefault", sets(prevented)),
    ],
  );
  {
    stopped: stopped^,
    prevented: prevented^,
  };
};

let node = (attrs): H.t =>
  Virtual_dom.Vdom.Node.div(~attrs, []) |> H.unsafe_convert_exn;

/* What has the focus when a probe on `1`, with no samples yet, does */
let probe = (): H.t => {
  let term = Test_MakeTerm.parse_exp("1");
  let id = Language.Exp.rep_id(term);
  let syntax =
    List.hd_exn(ProjectorInfo.utility_shown.exp_to_seg(~inline=true, term));
  let p_info =
    ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=false,
      ProjectorCore.mk(~id, Probe, syntax, ""),
      ~sample_focus=Language.Sample.Focus.init,
      ~statics=Test_ExplainThis.statics(term),
      ~dynamics=Util.Id.Map.singleton(id, []),
      ~elaborated=None,
    );
  let ctx: ProbeProj.probe_ctx = {
    id,
    ap_id: None,
    statics: Option.value_exn(p_info.statics),
    settings: ProbeProj.Settings.init,
    dynamics: Option.value_exn(p_info.dynamics),
    utility: p_info.utility,
    parent: _ => Ui_effect.Ignore,
    local: _ => Ui_effect.Ignore,
    sort: Exp,
    active_renderer_id: None,
    auto_rich_ready: false,
    rich_model: None,
    auto_rich_on: false,
    auto_unbounded: false,
    editor_active: true,
    p_info,
  };
  node([
    Virtual_dom.Vdom.Attr.on_keydown_js_of_ocaml(
      ProbeProj.key_handler(ctx, ~id, ~drawer_mode_active=false, ctx.local),
    ),
  ]);
};

let probe_leaves_keys = () => {
  let probe = probe();
  let is = (name, expected, actual) =>
    check(outcome, name, expected, actual);
  is("Ctrl+S", left, press(~ctrl=true, probe, "s"));
  is("Cmd+S", left, press(~meta=true, probe, "s"));
  is("Ctrl+Shift+S", left, press(~ctrl=true, ~shift=true, probe, "S"));
  is("any key the user may bind", left, press(~ctrl=true, probe, "j"));
  is("F7", left, press(probe, "F7"));
  is("P pins", taken, press(probe, "p"));
  is("Alt+P does not", left, press(~alt=true, probe, "p"));
  is("Space toggles window mode", taken, press(probe, " "));
  is("Ctrl+Space", left, press(~ctrl=true, probe, " "));
  is("Cmd+Space", left, press(~meta=true, probe, " "));
  is("/ toggles sticky samples", taken, press(probe, "/"));
  is("Ctrl+/ does not", left, press(~ctrl=true, probe, "/"));
  is("an arrow is the probe's", taken, press(probe, "ArrowLeft"));
};

/* Events without a target are not from a probe, and probe navigation walks
   probes matching the same selector within the active editor. */
let probe_target_and_navigation = () => {
  let no_target: Js.t(Js_of_ocaml.Dom_html.event) =
    Js.Unsafe.obj([|("target", Js.Unsafe.inject(Js.null))|])
    |> Js.Unsafe.coerce;
  check(
    bool,
    "event without target is not from a probe",
    false,
    Util.JsUtil.from_probe(no_target),
  );
  let id1 = Util.Id.mk();
  let id2 = Util.Id.mk();
  let focused = ref(None);
  let probes = ref([||]);
  let editor =
    Js.Unsafe.obj([|
      (
        "querySelectorAll",
        Js.Unsafe.inject(
          Js.wrap_callback(selector => {
            let matching =
              String.equal(Js.to_string(selector), ".live-offside[tabindex]")
                ? probes^ : [||];
            Js.Unsafe.obj([|
              ("length", Js.Unsafe.inject(Array.length(matching))),
              (
                "item",
                Js.Unsafe.inject(
                  Js.wrap_callback(i =>
                    i >= 0 && i < Array.length(matching)
                      ? Js.some(matching[i]) : Js.null
                  ),
                ),
              ),
            |]);
          }),
        ),
      ),
    |]);
  let mk_probe = (~id, ~top: float, ~left: float) => {
    let el =
      Js.Unsafe.obj([|
        ("parentNode", Js.Unsafe.inject(Js.null)),
        (
          "getBoundingClientRect",
          Js.Unsafe.inject(
            Js.wrap_callback(() =>
              Js.Unsafe.obj([|
                ("top", Js.Unsafe.inject(top)),
                ("left", Js.Unsafe.inject(left)),
              |])
            ),
          ),
        ),
        (
          "getAttribute",
          Js.Unsafe.inject(
            Js.wrap_callback(name =>
              String.equal(Js.to_string(name), "data-probe-id")
                ? Js.some(Js.string(Util.Id.to_string(id))) : Js.null
            ),
          ),
        ),
      |]);
    Js.Unsafe.set(
      el,
      "closest",
      Js.wrap_callback(selector => {
        let s = Js.to_string(selector);
        if (String.equal(s, ".live-offside[tabindex]")) {
          Js.some(el);
        } else if (String.equal(s, ".code-editor")) {
          Js.some(editor);
        } else {
          Js.null;
        };
      }),
    );
    Js.Unsafe.set(
      el,
      "focus",
      Js.wrap_callback(_ => {
        focused := Some(id);
        Js.Unsafe.set(FakePage.document(), "activeElement", el);
      }),
    );
    el;
  };
  let p1 = mk_probe(~id=id1, ~top=10., ~left=0.);
  let p2 = mk_probe(~id=id2, ~top=30., ~left=0.);
  probes := [|p2, p1|];
  let id_opt =
    option(testable(Fmt.of_to_string(Util.Id.to_string), Util.Id.equal));
  FakePage.with_props(
    FakePage.document(),
    [("activeElement", Js.Unsafe.inject(p1))],
    () => {
      check(
        id_opt,
        "Down moves to the next probe",
        Some(id2),
        Util.JsUtil.navigate_probes(`Down),
      );
      check(id_opt, "second probe focused", Some(id2), focused^);
      check(
        id_opt,
        "Down past the last probe returns None",
        None,
        Util.JsUtil.navigate_probes(`Down),
      );
      check(
        id_opt,
        "Up returns to the first probe",
        Some(id1),
        Util.JsUtil.navigate_probes(`Up),
      );
      check(id_opt, "first probe focused", Some(id1), focused^);
      check(
        id_opt,
        "Up past the first probe returns None",
        None,
        Util.JsUtil.navigate_probes(`Up),
      );
    },
  );
};

/* What a key pressed in the code editor, or in a probe in it, does to the
   program */
let editor_ignores_keys = () => {
  let performed = ref([]);
  let inject = (a: Web.CodeEditable.Update.t) =>
    Ui_effect.of_sync_fun(
      () => performed := performed^ @ [Web.CodeEditable.Update.show(a)],
      (),
    );
  let editor =
    Web.CodeEditable.View.view(
      ~globals=Web.Globals.Model.init(),
      ~signal=_ => Ui_effect.Ignore,
      ~edit_mode=
        Editable({
          inject,
          escape: _ => Ui_effect.Ignore,
          take_focus: _ => Ui_effect.Ignore,
          focus: Some(),
        }),
      ~dynamics=Language.Dynamics.Map.empty,
      ~lines=true,
      ~shown=true,
      Test_FormatShortcuts.editor("1"),
    )
    |> H.unsafe_convert_exn;
  let does = (~in_probe, key) => {
    performed := [];
    let outcome = press(~in_probe, editor, key);
    (performed^, outcome);
  };
  let is = (name, expected, actual) =>
    check(pair(list(string), outcome), name, expected, actual);
  let performs = (a: Action.t) => (
    [Web.CodeEditable.Update.show(Perform(a))],
    taken,
  );
  is("Backspace in a probe", ([], left), does(~in_probe=true, "Backspace"));
  is("a letter in a probe", ([], left), does(~in_probe=true, "x"));
  is(
    "Backspace in the editor",
    performs(Destruct(Local(Left, ByChar))),
    does(~in_probe=false, "Backspace"),
  );
  is(
    "a letter in the editor",
    performs(Insert("x")),
    does(~in_probe=false, "x"),
  );
};

/* The page is where a key the probe leaves ends up. */
let page_hears_keys = () => {
  let sent = ref([]);
  let inject = (a: Web.Page.Update.t) =>
    Ui_effect.of_sync_fun(
      () => sent := sent^ @ [Web.Page.Update.show(a)],
      (),
    );
  let page =
    node(Web.Page.View.handlers(~inject, Test_Undo.mk_model().current));
  let is = (name, key, action: Web.Page.Update.t) => {
    sent := [];
    check(
      outcome,
      name,
      taken,
      press(~ctrl=true, ~in_probe=true, page, key),
    );
    check(list(string), name, [Web.Page.Update.show(action)], sent^);
  };
  is("Ctrl+Z", "z", Globals(Undo));
  is("Ctrl+P", "p", Globals(Set(AutoprobeMode)));
};

/* The Probe action may remove the probe that has the focus, which would leave
   the keyboard with no one. */
let toggling_a_probe_focuses_the_editor = () => {
  let toggle = z => {
    FocusEffect.scheduled := None;
    let z = Test_Editing.perform(z, [Probe(ToggleManual)]);
    check(
      bool,
      "focus goes to the editor",
      true,
      switch (FocusEffect.scheduled^) {
      | Some(Editor) => true
      | Some(
          Cell | Probe(_) | TextArea(_) | TextAreaEdge(_) | EditorIfMissing(_) |
          Stay(_),
        )
      | None => false
      },
    );
    FocusEffect.scheduled := None;
    z;
  };
  let z = toggle(Test_FormatShortcuts.parse("1"));
  check(int, "probe added", 1, List.length(z.refractors.manuals));
  let z = toggle(z);
  check(int, "probe removed", 0, List.length(z.refractors.manuals));
};

/* A palette with every action on the key [overrides] and the defaults give */
let palette = (~overrides=[], ()): Test_PaletteHotkeys.palette => {
  let palette = Test_PaletteHotkeys.mk_palette();
  palette.refresh(List.map(A.all, ~f=a => (a, A.hotkey(~overrides, a))));
  palette;
};

let ran = (action: A.t) => ([A.label(action) ++ " 1"], true);
let nothing = ([], false);

let actions_in_probe = () => {
  let is = (name, expected, actual) =>
    check(Test_PaletteHotkeys.pressed, name, expected, actual);
  let { press, _ }: Test_PaletteHotkeys.palette = palette();
  is("Tidy Spacing", ran(TidySpacing), press(~in_probe=true, "ctrl+s"));
  is("Reformat", ran(Reformat), press(~in_probe=true, "ctrl+shift+s"));
  is("Probe", ran(Probe), press(~in_probe=true, "ctrl+e"));
  is("Select All", nothing, press(~in_probe=true, "ctrl+a"));
  is("in the editor", ran(SelectAll), press(~in_probe=false, "ctrl+a"));
  let { press, _ }: Test_PaletteHotkeys.palette =
    palette(
      ~overrides=[
        (A.label(TidySpacing), Some("ctrl+a")),
        (A.label(SelectAll), Some("ctrl+s")),
      ],
      (),
    );
  is("rebound", ran(TidySpacing), press(~in_probe=true, "ctrl+a"));
  is("rebound", nothing, press(~in_probe=true, "ctrl+s"));
};

let tests = [
  (
    "ProbeKeys",
    [
      test_case(
        "a probe leaves the keys it has no use for",
        `Quick,
        probe_leaves_keys,
      ),
      test_case(
        "probe selector matches targets and navigates probes",
        `Quick,
        probe_target_and_navigation,
      ),
      test_case(
        "the editor ignores keys pressed in a probe",
        `Quick,
        editor_ignores_keys,
      ),
      test_case(
        "the page hears keys pressed in a probe",
        `Quick,
        page_hears_keys,
      ),
      test_case(
        "toggling a probe focuses the editor",
        `Quick,
        toggling_a_probe_focuses_the_editor,
      ),
      test_case(
        "the palette runs what makes sense in a probe",
        `Quick,
        actions_in_probe,
      ),
    ],
  ),
];
