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
  is("Ctrl+Shift+S", left, press(~ctrl=true, ~shift=true, probe, "S"));
  is("any key the user may bind", left, press(~ctrl=true, probe, "j"));
  is(
    "Shift+Escape",
    {
      ...left,
      prevented: true,
    },
    press(~shift=true, probe, "Escape"),
  );
  is("F7", left, press(probe, "F7"));
  is("P pins", taken, press(probe, "p"));
  is("Alt+P does not", left, press(~alt=true, probe, "p"));
  is("Ctrl+Space", left, press(~ctrl=true, probe, " "));
  is("/ toggles sticky samples", taken, press(probe, "/"));
  is("Ctrl+/ does not", left, press(~ctrl=true, probe, "/"));
  is("an arrow is the probe's", taken, press(probe, "ArrowLeft"));
  Test_Keyboard.on(
    PC,
    () => {
      is("Back", left, press(~alt=true, probe, "ArrowLeft"));
      is("Forward", left, press(~alt=true, probe, "ArrowRight"));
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

let probe_controls_show_active_shortcuts = () =>
  Test_Keyboard.on(
    PC,
    () => {
      let globals = overrides =>
        Web.Globals.Model.init(
          ~settings={
            ...Web.Settings.Model.init,
            shortcut_overrides: overrides,
          },
          (),
        );
      let html = node => node |> H.unsafe_convert_exn |> H.to_string_html;
      let rebound =
        globals([
          (A.label(Probe), Some("ctrl+j")),
          (A.label(AutoProbe), Some("alt+q")),
        ]);
      let toggle_html =
        Web.ProbeControls.auto_probe_toggle(~globals=rebound, ~is_new=false)
        |> html;
      check(
        bool,
        "Auto Probe toggle shows rebound shortcut",
        true,
        String.is_substring(toggle_html, ~substring="Alt+Q"),
      );
      let panel_html =
        Virtual_dom.Vdom.Node.div(
          Web.ProbeControls.quick_ref_panel(
            ~globals=rebound,
            ~context_clss=[],
            [
              AddProbe,
              AutoProbe,
              SamplesToggle,
              Console,
              IconEmpty,
              IconPinHidden,
              IconOutsideFocus,
              Legend,
            ],
          ),
        )
        |> html;
      check(
        bool,
        "Quick Reference shows rebound Probe shortcut",
        true,
        String.is_substring(panel_html, ~substring="Ctrl+J"),
      );
      let unbound = globals([(A.label(Probe), None)]);
      let unbound_html =
        Virtual_dom.Vdom.Node.div(
          Web.ProbeControls.quick_ref_panel(
            ~globals=unbound,
            ~context_clss=[],
            [AddProbe],
          ),
        )
        |> html;
      check(
        bool,
        "Quick Reference omits Probe badge when unbound",
        false,
        String.is_substring(unbound_html, ~substring="Ctrl+P"),
      );
    },
  );

let works_in_probe_classification = () => {
  let editor_only =
    List.filter(A.all, ~f=a => !A.works_in_probe(a)) |> List.map(~f=A.label);
  let expected =
    List.map(
      [
        A.TydiAssistant,
        GoToDefinition,
        GoToPreviousProblem,
        GoToNextProblem,
        SelectCurrentTerm,
        SelectAll,
        ToggleSelectionFocus,
        SetSelectionFocusLeft,
        SetSelectionFocusRight,
        ExtendSelectionLeftByToken,
        ExtendSelectionRightByToken,
        Fold,
        Statics,
        Livelit,
        Introduce,
        ApplyCompletion,
      ],
      ~f=A.label,
    );
  check(
    list(string),
    "only caret/selection actions are excluded in probes",
    expected,
    editor_only,
  );
};

/* A focused .live-offside[tabindex] element carrying data-probe-id. */
let focused_probe_elem = (id: Id.t): Js.Unsafe.any => {
  let el_ref = ref(Js.Unsafe.obj([||]));
  let closest = selector =>
    String.equal(Js.to_string(selector), ".live-offside[tabindex]")
      ? Js.some(el_ref^) : Js.null;
  let get_attr = name =>
    String.equal(Js.to_string(name), "data-probe-id")
      ? Js.some(Js.string(Id.to_string(id))) : Js.null;
  let el =
    Js.Unsafe.obj([|
      ("closest", Js.Unsafe.inject(Js.wrap_callback(closest))),
      ("getAttribute", Js.Unsafe.inject(Js.wrap_callback(get_attr))),
    |]);
  el_ref := el;
  el;
};

let calc_editor =
    (
      ~autoprobe_mode=AutoProbe.Off,
      ~is_edited=true,
      model: Web.CodeEditable.Model.t,
    )
    : Web.CodeEditable.Model.t =>
  Web.CodeEditable.Update.calculate(
    ~settings=Language.CoreSettings.on,
    ~autoprobe_mode,
    ~is_edited,
    ~stitch=Fn.id,
    ~dynamics=Language.Dynamics.Map.empty,
    ~is_dynamic_term=true,
    model,
  );

let mk_editor =
    (~autoprobe_mode=AutoProbe.Off, source: string): Web.CodeEditable.Model.t => {
  let z = Parser.to_zipper(~root=Exp, source) |> Option.value_exn;
  Web.CodeEditable.Model.mk(Editor.Model.mk(z, ~root=Exp))
  |> calc_editor(~autoprobe_mode);
};

let step_editor =
    (
      ~autoprobe_mode=AutoProbe.Off,
      action: Web.CodeEditable.Update.t,
      model: Web.CodeEditable.Model.t,
    )
    : Web.CodeEditable.Model.t => {
  let settings = {
    ...Web.Settings.Model.init,
    core: Language.CoreSettings.on,
    autoprobe_mode,
  };
  let updated = Web.CodeEditable.Update.update(~settings, action, model);
  calc_editor(~autoprobe_mode, ~is_edited=updated.is_edit, updated.model);
};

let active_probe_ids = (model: Web.CodeEditable.Model.t): list(Id.t) => {
  let r = model.editor.state.zipper.refractors;
  let manual_probes =
    List.filter_map(r.manuals, ~f=((id, entry: Refractors.entry)) =>
      ProjectorCore.Kind.equal(entry.kind, Probe) ? Some(id) : None
    );
  let ephemerals = Id.Map.keys(r.multis.ephemerals);
  List.dedup_and_sort(~compare=Id.compare, manual_probes @ ephemerals);
};

/* Run the palette's contextual action bound to [hotkey] against a full page
   while [active] holds DOM focus (None for the active code editor). */
let press_page_palette_key =
    (
      ~overrides=[],
      ~active: option(Js.Unsafe.any),
      hotkey: string,
      page: Web.Page.Model.t,
    )
    : (Web.Page.Model.t, option(FocusEffect.target)) => {
  let dispatched = ref([]);
  let cursor =
    Web.Page.Selection.get_cursor_info(
      ~inject=
        u =>
          Ui_effect.of_sync_fun(() => dispatched := dispatched^ @ [u], ()),
      ~selection=page.selection,
      page,
    );
  let target =
    Option.value(
      active,
      ~default=Test_PaletteHotkeys.target(~in_probe=false),
    );
  let evt = Js.Unsafe.obj([|("target", target)|]);
  let active_prop =
    switch (active) {
    | Some(el) => el
    | None => Js.Unsafe.inject(Js.null)
    };
  FocusEffect.scheduled := None;
  FakePage.with_props(
    FakePage.document(), [("activeElement", active_prop)], () =>
    cursor.contextual_actions
    |> List.map(~f=Web.NinjaKeys.apply_override(~overrides))
    |> List.filter(~f=(a: Web.ContextualAction.t) =>
         Option.equal(String.equal, a.hotkey, Some(hotkey))
         && Web.NinjaKeys.accepts(a.id, evt)
       )
    |> List.filter_map(~f=(a: Web.ContextualAction.t) => a.update_action)
    |> List.iter(~f=Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn)
  );
  let page =
    List.fold_left(
      dispatched^,
      ~init=page,
      ~f=(p, u) => {
        let updated =
          Web.Page.Update.update(
            ~import_log=_ => (),
            ~get_log_and=_ => (),
            ~schedule_action=_ => (),
            u,
            p,
          );
        Web.Page.Update.calculate(
          ~schedule_action=_ => (),
          ~is_edited=updated.is_edit,
          ~dynamics=false,
          updated.model,
        );
      },
    );
  let focus_after = FocusEffect.scheduled^;
  FocusEffect.scheduled := None;
  (page, focus_after);
};

/* Run the palette's contextual action bound to [hotkey] while [active] holds
   DOM focus (None for the code editor). */
let press_palette_key =
    (
      ~overrides=[],
      ~autoprobe_mode=AutoProbe.Off,
      ~active: option(Js.Unsafe.any),
      hotkey: string,
      model: Web.CodeEditable.Model.t,
    )
    : (Web.CodeEditable.Model.t, option(FocusEffect.target)) => {
  let base = Test_Undo.mk_model().current;
  let cell: Web.CellEditor.Model.t = {
    editor: model,
    result: Web.EvalResult.Model.init,
  };
  let pad = Web.ScratchMode.Scratchpad.mk_code(~name="A", ~editor=cell, ());
  let page: Web.Page.Model.t = {
    ...base,
    globals: {
      ...base.globals,
      settings: {
        ...base.globals.settings,
        core: Language.CoreSettings.on,
        autoprobe_mode,
      },
    },
    editors:
      Scratch({
        current: 0,
        scratchpads: [pad],
      }),
    selection: Scratch(Cell(MainEditor)),
  };
  let (page', focus_after) =
    press_page_palette_key(~overrides, ~active, hotkey, page);
  let model' =
    switch (page'.editors) {
    | Scratch(m) =>
      switch (List.nth_exn(m.scratchpads, m.current).kind) {
      | Code({ editor, _ }) => editor.editor
      | Drv(_) => fail("expected Code scratchpad")
      }
    | Documentation(_)
    | Tutorial(_)
    | Exercises(_)
    | Config(_) => fail("expected Scratch mode")
    };
  (model', focus_after);
};

/* Focus [target_id]'s probe sample, then press the active shortcut for
   [hotkey] (defaulting to the active Probe shortcut) through the palette's
   action list. */
let focus_and_press =
    (
      ~overrides=[],
      ~autoprobe_mode=AutoProbe.Off,
      ~hotkey=?,
      target_id: Id.t,
      model: Web.CodeEditable.Model.t,
    )
    : (Web.CodeEditable.Model.t, option(FocusEffect.target)) => {
  let z = model.editor.state.zipper;
  let idx =
    ProjectorPerform.refractor_list(z)
    |> List.findi(~f=(_, id) => Id.equal(id, target_id))
    |> Option.value_exn(~message="target probe missing from refractor_list")
    |> fst;
  FocusEffect.scheduled := None;
  let model =
    step_editor(
      ~autoprobe_mode,
      Perform(Project(Focus(idx, Probe, None))),
      model,
    );
  let focused_id =
    switch (FocusEffect.scheduled^) {
    | Some(Probe(id)) => id
    | Some(
        Editor | Cell | TextArea(_) | TextAreaEdge(_) | EditorIfMissing(_) |
        Stay(_),
      )
    | None => fail("Focus did not schedule DOM focus on the probe")
    };
  let key =
    switch (hotkey) {
    | Some(k) => k
    | None => A.hotkey(~overrides, Probe) |> Option.value_exn
    };
  press_palette_key(
    ~overrides,
    ~autoprobe_mode,
    ~active=Some(focused_probe_elem(focused_id)),
    key,
    model,
  );
};

let add_probe_on =
    (id: Id.t, model: Web.CodeEditable.Model.t): Web.CodeEditable.Model.t => {
  let z = Zipper.add_manual(id, Probe, model.editor.state.zipper);
  {
    ...model,
    editor: {
      ...model.editor,
      state: {
        ...model.editor.state,
        zipper: z,
      },
    },
  }
  |> calc_editor(~is_edited=false);
};

let exp_id_of_root = (model: Web.CodeEditable.Model.t): Id.t => {
  let seg = model.editor.syntax.segment;
  Segment.root_id(Segment.skel(seg), seg);
};

let focused_binop_without_spaces = () => {
  let model = mk_editor("1+2");
  let plus_id = exp_id_of_root(model);
  let model = add_probe_on(plus_id, model);
  let focused =
    step_editor(Perform(Project(Focus(0, Probe, None))), model);
  check(
    bool,
    "focusing 1+2 leaves caret indicating 1 rather than +",
    false,
    Option.equal(
      Id.equal,
      Indicated.index(focused.editor.state.zipper),
      Some(plus_id),
    ),
  );
  let (after, focus_after) = focus_and_press(plus_id, model);
  check(
    list(string),
    "probe on 1+2 is removed and no probe on 1 is added",
    [],
    List.map(active_probe_ids(after), ~f=Id.to_string),
  );
  check(
    bool,
    "focus returns to the editor",
    true,
    switch (focus_after) {
    | Some(Editor) => true
    | Some(
        Cell | Probe(_) | TextArea(_) | TextAreaEdge(_) | EditorIfMissing(_) |
        Stay(_),
      )
    | None => false
    },
  );
};

let focused_binop_rebound_shortcut = () => {
  let overrides = [(A.label(Probe), Some("ctrl+j"))];
  let model = mk_editor("1+2");
  let plus_id = exp_id_of_root(model);
  let model = add_probe_on(plus_id, model);
  let (unchanged, _) =
    focus_and_press(~overrides, ~hotkey="ctrl+p", plus_id, model);
  check(
    int,
    "old key leaves probe intact",
    1,
    List.length(active_probe_ids(unchanged)),
  );
  let (after, _) =
    focus_and_press(~overrides, ~hotkey="ctrl+j", plus_id, model);
  check(
    int,
    "rebound key removes focused probe",
    0,
    List.length(active_probe_ids(after)),
  );
};

let root_exp = (model: Web.CodeEditable.Model.t): Language.Exp.t =>
  MakeTerm.from_zip_for_sem(model.editor.state.zipper, ~root=Exp).term;

let exp_ids =
    (info_map: Language.Statics.Map.t, pred: Id.t => bool): list(Id.t) =>
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
    switch (info) {
    | Language.Info.InfoExp(_) when pred(id) => [id, ...acc]
    | InfoExp(_)
    | InfoDrv(_)
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => acc
    }
  );

let focused_probe_keeps_other_probes = () => {
  let model = mk_editor("1+2;\n3+4");
  let (first, second) =
    switch (root_exp(model).term) {
    | Seq(e1, e2) => (Language.Exp.rep_id(e1), Language.Exp.rep_id(e2))
    /* Fixed literal above always parses to Seq. */
    | _ => fail("expected Seq")
    };
  let model = model |> add_probe_on(first) |> add_probe_on(second);
  let (after, _) = focus_and_press(first, model);
  check(
    list(string),
    "only the focused probe is removed",
    [Id.to_string(second)],
    List.map(active_probe_ids(after), ~f=Id.to_string),
  );
};

let focused_ephemeral_probe = () => {
  let model = mk_editor(~autoprobe_mode=AutoProbe.All, "1+2");
  let plus_id = exp_id_of_root(model);
  check(
    list(string),
    "autoprobe places ephemeral on 1+2",
    [Id.to_string(plus_id)],
    List.map(active_probe_ids(model), ~f=Id.to_string),
  );
  let (after, _) =
    focus_and_press(~autoprobe_mode=AutoProbe.All, plus_id, model);
  check(
    list(string),
    "focused ephemeral probe is hidden and stays hidden",
    [],
    List.map(active_probe_ids(after), ~f=Id.to_string),
  );
};

let focused_single_user_multi_probe_clears_anchor = () => {
  let model =
    mk_editor("let x = 1+2 in\nx")
    |> step_editor(Perform(Move(Start)))
    |> step_editor(Perform(Probe(ToggleManual)));
  let plus_id =
    switch (root_exp(model).term) {
    | Let(_, def, _) => Language.Exp.rep_id(def)
    /* Fixed literal above always parses to Let. */
    | _ => fail("expected Let")
    };
  check(
    list(string),
    "let toggle adds user multi-probe on 1+2",
    [Id.to_string(plus_id)],
    List.map(active_probe_ids(model), ~f=Id.to_string),
  );
  let (after, _) = focus_and_press(plus_id, model);
  check(
    list(string),
    "focused single-probe user multi is removed",
    [],
    List.map(active_probe_ids(after), ~f=Id.to_string),
  );
  check(
    bool,
    "single user multi anchor is cleared",
    true,
    Id.Map.is_empty(after.editor.state.zipper.refractors.multis.ids),
  );
};

let focused_user_multi_probe_under_autoprobe = () => {
  let model =
    mk_editor("let x = 1+2 in\nx")
    |> step_editor(Perform(Move(Start)))
    |> step_editor(Perform(Probe(ToggleManual)))
    |> calc_editor(~autoprobe_mode=AutoProbe.All, ~is_edited=false);
  let plus_id =
    switch (root_exp(model).term) {
    | Let(_, def, _) => Language.Exp.rep_id(def)
    /* Fixed literal above always parses to Let. */
    | _ => fail("expected Let")
    };
  check(
    bool,
    "1+2 is probed under autoprobe with existing user multi anchor",
    true,
    List.mem(active_probe_ids(model), plus_id, ~equal=Id.equal),
  );
  let (after, _) =
    focus_and_press(~autoprobe_mode=AutoProbe.All, plus_id, model);
  check(
    bool,
    "focused probe stays hidden when another multi anchor remains",
    false,
    List.mem(active_probe_ids(after), plus_id, ~equal=Id.equal),
  );
};

let focused_let_probe_does_not_drill = () => {
  let model = mk_editor("let a = let b = 1 in b in a");
  let inner_let_id =
    switch (root_exp(model).term) {
    | Let(_, def, _) => Language.Exp.rep_id(def)
    /* Fixed literal above always parses to Let. */
    | _ => fail("expected Let")
    };
  let model = add_probe_on(inner_let_id, model);
  let (after, _) = focus_and_press(inner_let_id, model);
  check(
    list(string),
    "focused probe on inner let is removed without adding a multi-probe",
    [],
    List.map(active_probe_ids(after), ~f=Id.to_string),
  );
  check(
    bool,
    "no multi-probe anchor added",
    true,
    Id.Map.is_empty(after.editor.state.zipper.refractors.multis.ids),
  );
};

let probe_key_without_probe_focus_toggles_at_caret = () => {
  let key = A.hotkey(~overrides=[], Probe) |> Option.value_exn;
  let model = mk_editor("1");
  let (added, _) = press_palette_key(~active=None, key, model);
  check(
    int,
    "adds probe at caret",
    1,
    List.length(active_probe_ids(added)),
  );
  let (removed, _) = press_palette_key(~active=None, key, added);
  check(
    int,
    "removes probe at caret",
    0,
    List.length(active_probe_ids(removed)),
  );
};

let pin_targets_focused_probe_despite_caret = () => {
  let model = mk_editor("let f = fun x -> x+1 in\nf(1)");
  let ap_id =
    switch (root_exp(model).term) {
    | Let(_, _, body) => Language.Exp.rep_id(body)
    /* Fixed literal above always parses to Let. */
    | _ => fail("expected Let")
    };
  let model =
    model |> add_probe_on(ap_id) |> step_editor(Perform(Move(Start)));
  check(
    bool,
    "caret is not indicating f(1)",
    false,
    Option.equal(
      Id.equal,
      Indicated.index(model.editor.state.zipper),
      Some(ap_id),
    ),
  );
  let sample: Language.Sample.t = {
    id: 0,
    syntax_id: ap_id,
    value: Language.IdTagged.FreshGrammar.Exp.int(2),
    env: Language.Sample.Env.empty,
    call_stack: [],
    args: None,
    time: 0.,
    seq: 0,
    step_start: 0,
    step_end: 1,
    origin: Probe,
    frame: None,
  };
  let p_info =
    ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=true,
      ProjectorCore.mk(
        ~id=ap_id,
        Probe,
        CachedSyntax.refractor_syntax_piece(
          ap_id,
          model.editor.syntax.term_data,
        ),
        "",
      ),
      ~sample_focus=Language.Sample.Focus.init,
      ~statics=model.statics.info_map,
      ~dynamics=Id.Map.singleton(ap_id, [sample]),
      ~elaborated=None,
    );
  let dispatched = ref([]);
  let ctx: ProbeProj.probe_ctx = {
    id: ap_id,
    ap_id: Some(ap_id),
    statics: Option.value_exn(p_info.statics),
    settings: ProbeProj.Settings.init,
    dynamics: Option.value_exn(p_info.dynamics),
    utility: p_info.utility,
    parent: a =>
      Ui_effect.of_sync_fun(() => dispatched := dispatched^ @ [a], ()),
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
  let probe_node =
    node([
      Virtual_dom.Vdom.Attr.on_keydown_js_of_ocaml(
        ProbeProj.key_handler(
          ctx,
          ~id=ap_id,
          ~drawer_mode_active=false,
          ctx.local,
        ),
      ),
    ]);
  ignore(press(probe_node, "p"));
  let pin_action =
    switch (dispatched^) {
    | [ProjectorBase.Probe(Pin(_, target_ap) as a)] =>
      check(
        bool,
        "Pin targets f(1)'s ap_id rather than caret",
        true,
        Id.equal(target_ap, ap_id),
      );
      a;
    | []
    | [_, _, ..._]
    | [
        Probe(
          ToggleManual | ToggleAuto | ToggleStatics | StepInto(_) | Remove(_) |
          RemoveAll,
        ) |
        SampleFocus(_) |
        Remove |
        Escape(_) |
        EscapeToLineEnd(_) |
        SetSyntax(_) |
        JoinTextLines(_) |
        FocusById(_),
      ] =>
      fail("expected Probe(Pin) action")
    };
  let pinned = step_editor(Perform(Probe(pin_action)), model);
  check(
    bool,
    "Pin pins f(1)'s call stack",
    true,
    switch (pinned.editor.state.zipper.refractors.sample_focus.pinned_stack) {
    | Some([{ id: pinned_id, _ }, ..._]) => Id.equal(pinned_id, ap_id)
    | Some([])
    | None => false
    },
  );
};

let focused_probe_in_inactive_cell = () => {
  let spec =
    Web.CodeExercise.blank_spec(
      ~title="probe cells",
      ~module_name="ProbeCells",
      ~point_distribution={
        test_validation: 10,
        mutation_testing: 40,
        impl_grading: 50,
      },
      ~required_tests=0,
      ~provided_tests=0,
      ~num_wrong_impls=0,
    );
  let with_probe = source => {
    let m = mk_editor(source);
    let id = exp_id_of_root(m);
    (Zipper.add_manual(id, Probe, m.editor.state.zipper), id);
  };
  let (prelude_z, prelude_id) = with_probe("10+20");
  let (impl_z, impl_id) = with_probe("1+2");
  let (tests_z, tests_id) = with_probe("3+4");
  let spec = {
    ...spec,
    prelude: prelude_z,
    your_impl: impl_z,
    your_tests: {
      ...spec.your_tests,
      tests: tests_z,
    },
  };
  let base = Test_Undo.mk_model().current;
  let ex =
    Web.CodeExerciseMode.Model.of_spec(
      ~settings=base.globals.settings,
      ~instructor_mode=false,
      spec,
    );
  let cell_sel = pos =>
    Web.Editors.Selection.Exercises(Code(Cell(pos, MainEditor)));
  let page: Web.Page.Model.t =
    Web.Page.Update.calculate(
      ~schedule_action=_ => (),
      ~is_edited=true,
      ~dynamics=false,
      {
        ...base,
        editors:
          Exercises({
            current: 0,
            exercises: [Code(ex)],
          }),
        selection: cell_sel(YourImpl),
      },
    );
  let probes_of = (pos, p: Web.Page.Model.t) =>
    switch (p.editors) {
    | Exercises({ exercises: [Code(e), ..._], _ }) =>
      active_probe_ids(Web.CodeExercise.get_stitched(pos, e.cells).editor)
    | Scratch(_)
    | Documentation(_)
    | Tutorial(_)
    | Exercises(_)
    | Config(_) => fail("expected CodeExercise")
    };
  let key = A.hotkey(~overrides=[], Probe) |> Option.value_exn;
  /* Active cell is YourImpl; DOM focus is on the probe in YourTests. */
  let (after, focus_after) =
    press_page_palette_key(
      ~active=Some(focused_probe_elem(tests_id)),
      key,
      page,
    );
  check(
    list(string),
    "focused probe in inactive YourTestsValidation cell is removed",
    [],
    List.map(probes_of(YourTestsValidation, after), ~f=Id.to_string),
  );
  check(
    list(string),
    "active YourImpl cell keeps its probe",
    [Id.to_string(impl_id)],
    List.map(probes_of(YourImpl, after), ~f=Id.to_string),
  );
  check(
    string,
    "owning YourTestsValidation cell becomes active",
    Web.Editors.Selection.show(cell_sel(YourTestsValidation)),
    Web.Editors.Selection.show(after.selection),
  );
  check(
    bool,
    "focus returns to the owning editor",
    true,
    switch (focus_after) {
    | Some(Editor) => true
    | Some(
        Cell | Probe(_) | TextArea(_) | TextAreaEdge(_) | EditorIfMissing(_) |
        Stay(_),
      )
    | None => false
    },
  );
  /* DOM focus on a probe in read-only Prelude must leave Prelude intact and
     not steal selection or focus. */
  let (after_ro, focus_ro) =
    press_page_palette_key(
      ~active=Some(focused_probe_elem(prelude_id)),
      key,
      page,
    );
  check(
    list(string),
    "read-only Prelude probe is unchanged",
    [Id.to_string(prelude_id)],
    List.map(probes_of(Prelude, after_ro), ~f=Id.to_string),
  );
  check(
    string,
    "selection stays on YourImpl when focused probe is read-only",
    Web.Editors.Selection.show(cell_sel(YourImpl)),
    Web.Editors.Selection.show(after_ro.selection),
  );
  check(
    bool,
    "no focus scheduled for read-only probe",
    true,
    Option.is_none(focus_ro),
  );
};

type probe_scenario =
  | Manual_off
  | Autoprobe_all
  | Manual_under_autoprobe;

let show_probe_scenario =
  fun
  | Manual_off => "manual"
  | Autoprobe_all => "autoprobe"
  | Manual_under_autoprobe => "manual+autoprobe";

/* Focusing a probe and pressing the Probe key removes or hides that exact
   probe and returns focus to its editor; without AutoProbe overriding the
   line, no other probe changes. */
let probe_key_hides_focused_probe =
    (
      ~autoprobe_mode=AutoProbe.Off,
      ~exact_set: bool,
      target_id: Id.t,
      model: Web.CodeEditable.Model.t,
    )
    : bool => {
  let before = active_probe_ids(model);
  let expected = List.filter(before, ~f=id => !Id.equal(id, target_id));
  let (after_model, focus_after) =
    focus_and_press(~autoprobe_mode, target_id, model);
  let after = active_probe_ids(after_model);
  let probes_ok =
    exact_set
      ? List.equal(Id.equal, expected, after)
      : !List.mem(after, target_id, ~equal=Id.equal);
  probes_ok
  && (
    switch (focus_after) {
    | Some(Editor) => true
    | Some(
        Cell | Probe(_) | TextArea(_) | TextAreaEdge(_) | EditorIfMissing(_) |
        Stay(_),
      )
    | None => false
    }
  );
};

/* Small programs (both compact like `1+2` and spaced) for fast probing laws. */
let small_program_with_probe = {
  open QCheck.Gen;
  let atom = oneof_list(["1", "2", "true", "false", "x", "\"a\""]);
  let op = oneof_list(["+", "-", "*", "==", "++"]);
  let sp = bool |> map(b => b ? " " : "");
  let rec expr = depth =>
    if (depth <= 0) {
      atom;
    } else {
      let sub = delay(() => expr(depth - 1));
      oneof([
        atom,
        map4((a, s, o, b) => a ++ s ++ o ++ s ++ b, sub, sp, op, sub),
        map3((a, s, b) => "(" ++ a ++ "," ++ s ++ b ++ ")", sub, sp, sub),
        map3((a, s, b) => "[" ++ a ++ "," ++ s ++ b ++ "]", sub, sp, sub),
        map3((a, s, b) => a ++ ";" ++ s ++ b, sub, sp, sub),
        map2((s, a) => "let x" ++ s ++ "=" ++ s ++ a ++ " in x", sp, sub),
        map(a => "(fun x -> " ++ a ++ ")(1)", sub),
        map2((a, b) => "if true then " ++ a ++ " else " ++ b, sub, sub),
      ]);
    };
  let gen_src =
    int_range(1, 2)
    >>= (d => pair(expr(d), option(expr(1))))
    |> map(((a, b)) =>
         switch (b) {
         | None => a
         | Some(b) => a ++ ";\n" ++ b
         }
       );
  let scenario_gen =
    oneof_list([Manual_off, Autoprobe_all, Manual_under_autoprobe]);
  QCheck.make(
    ~print=
      ((src, idx, sc)) =>
        Printf.sprintf(
          "%s [probe #%d, %s]",
          src,
          idx,
          show_probe_scenario(sc),
        ),
    triple(gen_src, int_range(0, 100), scenario_gen),
  );
};

let focused_probe_key_law =
  QuickAndSlow.law(
    ~quick=40,
    ~count=300,
    "probe_key_removes_only_focused_probe",
    small_program_with_probe,
    ((source, choice, scenario)) => {
      let (autoprobe_mode, exact_set, model) =
        switch (scenario) {
        | Manual_off =>
          let m = mk_editor(source);
          let candidates =
            exp_ids(m.statics.info_map, id =>
              ProbePerform.can_probe(id, m.statics.info_map)
              && Id.Map.mem(m.editor.syntax.term_data, id)
            );
          let m =
            switch (candidates) {
            | [] => m
            | [_, ..._] =>
              let target_id =
                List.nth_exn(candidates, choice mod List.length(candidates));
              add_probe_on(target_id, m);
            };
          (AutoProbe.Off, true, m);
        | Autoprobe_all => (
            AutoProbe.All,
            true,
            mk_editor(~autoprobe_mode=AutoProbe.All, source),
          )
        | Manual_under_autoprobe =>
          let m =
            mk_editor(source)
            |> step_editor(Perform(Move(Start)))
            |> step_editor(Perform(Probe(ToggleManual)))
            |> calc_editor(~autoprobe_mode=AutoProbe.All, ~is_edited=false);
          (AutoProbe.All, false, m);
        };
      let probes = active_probe_ids(model);
      switch (probes) {
      | [] => true
      | [_, ..._] =>
        let probe_id = List.nth_exn(probes, choice mod List.length(probes));
        probe_key_hides_focused_probe(
          ~autoprobe_mode,
          ~exact_set,
          probe_id,
          model,
        );
      };
    },
  );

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
      test_case(
        "probe controls reflect active shortcut overrides",
        `Quick,
        probe_controls_show_active_shortcuts,
      ),
      test_case(
        "works_in_probe classifies every action",
        `Quick,
        works_in_probe_classification,
      ),
      test_case(
        "Probe key removes focused probe on 1+2 without spaces",
        `Quick,
        focused_binop_without_spaces,
      ),
      test_case(
        "rebound Probe key removes focused probe",
        `Quick,
        focused_binop_rebound_shortcut,
      ),
      test_case(
        "Probe key removes only the focused probe",
        `Quick,
        focused_probe_keeps_other_probes,
      ),
      test_case(
        "Probe key hides focused ephemeral probe",
        `Quick,
        focused_ephemeral_probe,
      ),
      test_case(
        "Probe key clears single-probe user multi anchor",
        `Quick,
        focused_single_user_multi_probe_clears_anchor,
      ),
      test_case(
        "Probe key hides focused user multi probe under autoprobe",
        `Quick,
        focused_user_multi_probe_under_autoprobe,
      ),
      test_case(
        "Probe key removes focused let probe without drilling",
        `Quick,
        focused_let_probe_does_not_drill,
      ),
      test_case(
        "Probe key without probe focus toggles at caret",
        `Quick,
        probe_key_without_probe_focus_toggles_at_caret,
      ),
      test_case(
        "Probe key removes focused probe in an inactive cell",
        `Quick,
        focused_probe_in_inactive_cell,
      ),
      test_case(
        "Pin targets focused probe despite caret neighbour",
        `Quick,
        pin_targets_focused_probe_despite_caret,
      ),
    ]
    @ focused_probe_key_law,
  ),
];
