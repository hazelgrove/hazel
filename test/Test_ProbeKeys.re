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
    (~ctrl=false, ~shift=false, ~alt=false, ~in_probe=true, node, key)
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
      ("metaKey", bool(false)),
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

let probe_node =
    (~parent, ~local, ~drawer_mode_active, p_info: ProjectorBase.info): H.t => {
  let ctx: ProbeProj.probe_ctx = {
    id: p_info.id,
    ap_id: None,
    statics: Option.value_exn(p_info.statics),
    settings: ProbeProj.Settings.init,
    dynamics: Option.value_exn(p_info.dynamics),
    utility: p_info.utility,
    parent,
    local,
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
      ProbeProj.key_handler(ctx, ~id=ctx.id, ~drawer_mode_active, local),
    ),
  ]);
};

/* What has the focus when a probe on `1`, with no samples yet, does */
let probe = (): H.t => {
  let term = Test_MakeTerm.parse_exp("1");
  let id = Language.Exp.rep_id(term);
  let syntax =
    List.hd_exn(ProjectorInfo.utility_shown.exp_to_seg(~inline=true, term));
  let p_info =
    ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=true,
      ProjectorCore.mk(~id, Probe, syntax, ""),
      ~sample_focus=Language.Sample.Focus.init,
      ~statics=Test_ExplainThis.statics(term),
      ~dynamics=Util.Id.Map.singleton(id, []),
      ~elaborated=None,
    );
  probe_node(
    ~parent=_ => Ui_effect.Ignore,
    ~local=_ => Ui_effect.Ignore,
    ~drawer_mode_active=false,
    p_info,
  );
};

let probe_leaves_keys = () => {
  let probe = probe();
  let is = (name, expected, actual) =>
    check(outcome, name, expected, actual);
  is("Ctrl+S", left, press(~ctrl=true, probe, "s"));
  is("Ctrl+Shift+S", left, press(~ctrl=true, ~shift=true, probe, "S"));
  is("any key the user may bind", left, press(~ctrl=true, probe, "j"));
  is("Shift+Escape", taken, press(~shift=true, probe, "Escape"));
  is("F7", left, press(probe, "F7"));
  is("P pins", taken, press(probe, "p"));
  is("Alt+P does not", left, press(~alt=true, probe, "p"));
  is("Ctrl+Space", left, press(~ctrl=true, probe, " "));
  is("/ toggles sticky samples", taken, press(probe, "/"));
  is("Ctrl+/ does not", left, press(~ctrl=true, probe, "/"));
  is("an arrow is the probe's", taken, press(probe, "ArrowLeft"));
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
      ~lines=false,
      ~shown=false,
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
      Web.CodeEditable.Model.mk(
        Haz3lcore.Editor.Model.mk(Haz3lcore.Zipper.init(), ~root=Exp),
      ),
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
      press(~shift=true, ~in_probe=true, page, key),
    );
    check(list(string), name, [Web.Page.Update.show(action)], sent^);
  };
  is("Shift+F7", "F7", Benchmark(Start));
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
  let z = toggle(Test_Editing.parse_zipper("1¦"));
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
  is("Probe", ran(Probe), press(~in_probe=true, "ctrl+p"));
  is("Auto Probe", ran(AutoProbe), press(~in_probe=true, "alt+p"));
  is("Apply Completion", nothing, press(~in_probe=true, "alt+m"));
  is("Select All", nothing, press(~in_probe=true, "ctrl+a"));
  is("in the editor", ran(SelectAll), press(~in_probe=false, "ctrl+a"));
  let { press, _ }: Test_PaletteHotkeys.palette =
    palette(
      ~overrides=[
        (A.label(Probe), Some("ctrl+a")),
        (A.label(SelectAll), Some("ctrl+s")),
      ],
      (),
    );
  is("rebound", ran(Probe), press(~in_probe=true, "ctrl+a"));
  is("rebound", nothing, press(~in_probe=true, "ctrl+s"));
};

/* Install the editor's real actions once, then move focus between presses. */
let probe_shortcut = z => {
  module C = Web.CodeEditable;
  let issued = ref([]);
  let inject = update =>
    Ui_effect.of_sync_fun(() => issued := [update, ...issued^], ());
  let cursor =
    C.Selection.get_cursor_info(
      ~inject,
      ~selection=(),
      C.Model.mk(Editor.Model.mk(z, ~root=Exp)),
    );
  module P = Test_PaletteHotkeys;
  let palette = P.load();
  P.set_data(palette, Web.NinjaKeys.data(cursor.contextual_actions));
  id => {
    issued := [];
    let target = P.target_with_id(~in_probe=Option.is_some(id), id);
    FakePage.with_props(FakePage.document(), [("activeElement", target)], () => {
      check(
        bool,
        "Probe took Ctrl+P",
        true,
        P.send(palette, "ctrl+p", target),
      )
    });
    switch (issued^) {
    | [C.Update.Perform(action)] => action
    | updates =>
      failf("expected one editor action, got %d", List.length(updates))
    };
  };
};

/* The same shortcut follows sample focus even when the caret indicates 2. */
let toggle_focused_sum = () => {
  let z =
    Test_Editing.perform(
      Test_Editing.parse_zipper("1+2¦"),
      [Select(All), Probe(ToggleManual)],
    );
  let (id, _) = List.hd_exn(z.refractors.manuals);
  let z = Option.value_exn(Move.jump_to_tile(z, id));
  let press = probe_shortcut(z);
  check(
    bool,
    "caret indicates a different term",
    true,
    Option.exists(Indicated.index(z), ~f=other => !Id.equal(other, id)),
  );
  check(
    string,
    "editor uses the caret",
    Action.show(Probe(ToggleManual)),
    Action.show(press(None)),
  );
  let action = press(Some(id));
  check(
    bool,
    "sample uses the focused probe",
    true,
    Action.equal(Probe(ToggleFocused(id)), action),
  );
  let z = Test_Editing.perform(z, [action]);
  check(
    int,
    "no probe left on either term",
    0,
    List.length(z.refractors.manuals),
  );
  FocusEffect.scheduled := None;
};

/* An automatic sample can itself be the anchor for Auto Probe. */
let toggle_focused_root = () => {
  let z = Test_Editing.parse_zipper("1¦");
  let syntax = CachedSyntax.init(z);
  let info_map =
    Test_Editing.statics_of(~settings=Language.CoreSettings.on, z).info_map;
  let refresh = z =>
    z
    |> ProbePerform.add_ids_from_multi_term(~syntax, ~info_map)
    |> AutoProbePerform.update_autoprobe(~mode=All, ~syntax, ~info_map);
  let z = refresh(z);
  let id = Option.value_exn(AutoProbePerform.program_root_id(syntax));
  check(bool, "root sample", true, ProbePerform.has_probe(id, z));
  let action = probe_shortcut(z, Some(id));
  let z = Test_Editing.perform(z, [action]) |> refresh;
  FocusEffect.scheduled := None;
  check(
    bool,
    "root sample stays hidden",
    false,
    ProbePerform.has_probe(id, z),
  );
};

/* A stale focused ID must not take focus away from another cell. */
let foreign_probe = () => {
  let z = Test_Editing.parse_zipper("2¦");
  FocusEffect.scheduled := None;
  let result = Test_Editing.perform(z, [Probe(ToggleFocused(Id.mk()))]);
  check(int, "no new probe", 0, List.length(result.refractors.manuals));
  check(
    bool,
    "no focus request",
    true,
    Option.is_none(FocusEffect.scheduled^),
  );
};

/* Tabbing to a sample activates its cell just as arrow navigation does. */
let tab_to_probe = () => {
  module D = Test_ProbeDrawer;
  let info = D.probe([D.G.int(1)]);
  let sent = ref([]);
  let parent = a => Ui_effect.of_sync_fun(() => sent := [a, ...sent^], ());
  let sample =
    D.view(~editor_active=false, ~parent, info, D.plain).offside
    |> Option.value_exn
    |> H.unsafe_convert_exn;
  H.trigger(sample, ~event_name="onfocus");
  check(
    bool,
    "focus by ID in the owning cell",
    true,
    Poly.equal(sent^, [ProjectorBase.FocusById(info.id)]),
  );
};

let tests = [
  (
    "ProbeKeys",
    [
      test_case("Tab to a probe in another cell", `Quick, tab_to_probe),
      test_case("ignore a foreign probe", `Quick, foreign_probe),
      test_case("remove the focused sum", `Quick, toggle_focused_sum),
      test_case(
        "remove the focused automatic sample",
        `Quick,
        toggle_focused_root,
      ),
      test_case(
        "a probe leaves the keys it has no use for",
        `Quick,
        probe_leaves_keys,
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
