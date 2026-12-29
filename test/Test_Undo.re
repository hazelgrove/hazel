open Alcotest;
open Web;

/* Integration tests for the page-level undo/redo mechanics in History.re.
 * These drive History.Update.update with real page actions, the same code
 * path the UI uses (Globals(ActiveEditor(_)) for edits, Globals(Undo/Redo)
 * for history navigation). */

let mk_model = (): History.Model.t => {
  let globals = Globals.Model.init();
  let (default_current, slides) = Lazy.force(Init.startup).scratch;
  let default_names = List.map(~f=fst, slides);
  let scratch =
    ScratchMode.Persist.load_all(
      "scratch",
      ~settings=globals.settings.core,
      ~default_names,
      ~default_current,
    );
  let editors: Editors.Model.t = Scratch(scratch);
  let page: Page.Model.t = {
    globals,
    editors,
    explain_this: ExplainThisModel.init,
    selection: Editors.Selection.default_selection(editors),
  };
  {
    current: page,
    undo_stack: [],
    redo_stack: [],
  };
};

let apply = (model: History.Model.t, action: Page.Update.t): History.Model.t =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    model,
  ).
    model;

let insert = (s: string): Page.Update.t =>
  Globals(ActiveEditor(Insert(s)));
let move_right: Page.Update.t =
  Globals(ActiveEditor(Move(Local(Right, ByChar))));
let undo: Page.Update.t = Globals(Undo);
let redo: Page.Update.t = Globals(Redo);

let text_of = (model: History.Model.t): string =>
  Page.Update.get_editor(model.current).editor.state.zipper
  |> Haz3lcore.Zipper.zip
  |> Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[]);

let undo_len = (model: History.Model.t) => List.length(model.undo_stack);
let redo_len = (model: History.Model.t) => List.length(model.redo_stack);

/* Pins */

let focus_action = (a: Haz3lcore.Action.sample_focus): Page.Update.t =>
  Globals(ActiveEditor(Project(SampleFocus(a))));
/* The stack is never checked against samples during update. */
let call_stack: Language.CallStack.t = [
  {
    id: Haz3lcore.Id.mk(),
    name: Some("f"),
    fn_def_id: None,
  },
];
let pin: Page.Update.t = focus_action(TogglePin(call_stack));
let focus_of = (model: History.Model.t): Language.Sample.Focus.t =>
  Page.Update.get_editor(model.current).editor.state.zipper.refractors.
    sample_focus;
let pinned = (model: History.Model.t) =>
  Option.is_some(focus_of(model).pinned_stack);

/* Probe UI actions */

/* "1" with a manual probe on it; placing one needs statics. */
let with_probe = (): History.Model.t => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  let m =
    apply(mk_model(), insert("1"))
    |> History.Update.calculate(
         ~schedule_action=_ => (),
         ~is_edited=true,
         ~dynamics=false,
       );
  apply(m, Globals(ActiveEditor(Probe(ToggleManual))));
};
let probe_model = (model: History.Model.t): string => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  snd(List.hd_exn(z.refractors.manuals)).model;
};
/* The first manual probe's model after a probe-local action, as
 * ProjectorView computes it. */
let probe_updated =
    (model: History.Model.t, a: Haz3lcore.ProbeProj.action): string => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  let (id, entry: Haz3lcore.Refractors.entry) =
    List.hd_exn(z.refractors.manuals);
  let (module P) = Haz3lcore.ProjectorInit.to_module(Probe);
  let syntax: Haz3lcore.Base.piece =
    Secondary({
      id: Haz3lcore.Id.mk(),
      content: Whitespace(" "),
    });
  let info =
    Haz3lcore.ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=false,
      Haz3lcore.ProjectorCore.mk(~id, Probe, syntax, entry.model),
      ~sample_focus=z.refractors.sample_focus,
      ~statics=Language.Statics.Map.empty,
      ~dynamics=Language.Dynamics.Map.empty,
      ~elaborated=None,
    );
  let action =
    Haz3lcore.ProbeProj.sexp_of_action(a) |> Sexplib.Sexp.to_string;
  P.update(entry.model, info, action);
};
/* A probe-local action on the first manual probe, as ProjectorView sends it. */
let probe_local =
    (model: History.Model.t, a: Haz3lcore.ProbeProj.action): Page.Update.t =>
  Globals(
    ActiveEditor(Project(SetModel(0, Probe, probe_updated(model, a)))),
  );
/* Whether model_step keeps SetModel(0, kind, new_model) an undo step. */
let model_step_historic =
    (
      before: CodeEditable.Model.t,
      kind: Haz3lcore.ProjectorCore.Kind.t,
      new_model: string,
    )
    : bool =>
  CodeEditable.Update.model_step(
    Project(SetModel(0, kind, new_model)),
    before,
    Updated.return(before),
  ).
    historic;

let edit = (a: Haz3lcore.Action.t): Page.Update.t =>
  Globals(ActiveEditor(a));

let zipper = (m: History.Model.t) =>
  Page.Update.get_editor(m.current).editor.state.zipper;

let ids = m =>
  Haz3lcore.(Segment.IDs.all(Zipper.unselect_and_zip(zipper(m))));

let back = edit(Move(Local(Left, ByChar)));
let backspace = edit(Destruct(Local(Left, ByChar)));

let hole_identity =
  test_case(
    "only the replacement hole inherits the deleted id, until refill",
    `Quick,
    () => {
      let typed = apply(mk_model(), insert("a"));
      let hole = apply(typed, backspace);
      let filled = apply(hole, insert("b"));
      let same = List.equal(Haz3lcore.Id.equal, ids(typed));
      check(bool, "deletion", true, same(ids(hole)));
      check(bool, "refill", true, same(ids(filled)));
    },
  );

/* Deleting the [ left its id for the next hole, but undo brought the [
   back first. The new ( and the old [ looked like parts of one form. */
let undone_deletion =
  test_case(
    "type beside a delimiter that undo brought back",
    `Quick,
    () => {
      let m =
        [
          insert("["),
          insert("a"),
          back,
          backspace,
          undo,
          back,
          insert("f"),
        ]
        |> List.fold_left(~init=mk_model(), ~f=apply);
      check(
        bool,
        "distinct pieces after f",
        false,
        List.contains_dup(ids(m), ~compare=Haz3lcore.Id.compare),
      );
      check(string, "program", "f([a", text_of(apply(m, insert("("))));
    },
  );

let undo_space =
  test_case(
    "a hole restored by undo still stands for the typed space",
    `Quick,
    () => {
      let m =
        [insert("1"), insert("2"), back, insert(" "), insert("+")]
        |> List.fold_left(~init=mk_model(), ~f=apply);
      check(string, "first time", "1 +2", text_of(m));
      let again = apply(apply(m, undo), insert("+"));
      check(string, "after undo", text_of(m), text_of(again));
    },
  );

let tests = (
  "Undo",
  [
    hole_identity,
    undone_deletion,
    undo_space,
    test_case(
      "edit then undo restores the original state",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        check(
          bool,
          "insert changed the program",
          true,
          !String.equal(text_of(m1), t0),
        );
        check(int, "edit pushed one undo entry", 1, undo_len(m1));
        let m2 = apply(m1, undo);
        check(string, "undo restores original text", t0, text_of(m2));
        check(
          bool,
          "undo restores the exact pre-edit model",
          true,
          phys_equal(m2.current, m0.current),
        );
        check(int, "undo stack is empty again", 0, undo_len(m2));
        check(int, "undone edit moved to redo stack", 1, redo_len(m2));
      },
    ),
    test_case(
      "undo does not undo the undo",
      `Quick,
      () => {
        let m0 = mk_model();
        let t0 = text_of(m0);
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, insert("2"));
        check(int, "two edits pushed two undo entries", 2, undo_len(m2));
        let m3 = apply(m2, undo);
        check(
          string,
          "first undo returns to the intermediate state",
          t1,
          text_of(m3),
        );
        /* If undo were itself historic, this second undo would bounce
         * forward to the post-"2" state instead of walking further back. */
        let m4 = apply(m3, undo);
        check(
          string,
          "second undo keeps walking back to the original",
          t0,
          text_of(m4),
        );
        check(int, "undo stack is empty", 0, undo_len(m4));
        check(int, "both edits are on the redo stack", 2, redo_len(m4));
      },
    ),
    test_case(
      "undo with no history is rejected and changes nothing",
      `Quick,
      () => {
        let m0 = mk_model();
        switch (apply(m0, undo)) {
        | _ => fail("undo on an empty stack should raise InvalidAction")
        | exception Updated.InvalidAction => ()
        };
      },
    ),
    test_case(
      "redo restores the undone edit",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        let m3 = apply(m2, redo);
        check(string, "redo restores the edited text", t1, text_of(m3));
        check(
          bool,
          "redo restores the exact post-edit model",
          true,
          phys_equal(m3.current, m1.current),
        );
        check(int, "redo moved the entry back to undo", 1, undo_len(m3));
        check(int, "redo stack is empty again", 0, redo_len(m3));
        switch (apply(m3, redo)) {
        | _ => fail("redo with nothing to redo should raise InvalidAction")
        | exception Updated.InvalidAction => ()
        };
      },
    ),
    test_case(
      "a new edit clears the redo stack",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, undo);
        check(int, "undo left a redo entry", 1, redo_len(m2));
        let m3 = apply(m2, insert("2"));
        check(int, "new edit cleared the redo stack", 0, redo_len(m3));
        check(int, "new edit pushed an undo entry", 1, undo_len(m3));
      },
    ),
    test_case(
      "non-historic actions leave both stacks untouched",
      `Quick,
      () => {
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, undo);
        /* Caret movement is not historic (Action.is_historic) */
        let m3 = apply(m2, move_right);
        check(int, "move did not push an undo entry", 0, undo_len(m3));
        check(int, "move preserved the redo stack", 1, redo_len(m3));
        let m4 = apply(m3, redo);
        check(
          string,
          "redo still works after a non-historic action",
          t1,
          text_of(m4),
        );
      },
    ),
    test_case(
      "undo after pasting over part of a word restores the word",
      `Quick,
      () => {
        let act = (a: Haz3lcore.Action.t): Page.Update.t =>
          Globals(ActiveEditor(a));
        let m0 = mk_model();
        let m1 = apply(m0, act(Select(All)));
        let m2 = apply(m1, act(Paste("let foobar = 1 in foobar")));
        let t2 = text_of(m2);
        check(string, "program pasted", "let foobar = 1 in foobar", t2);
        let n2 = undo_len(m2);
        /* caret after `foo`, then Shift+Right three times selects `bar` */
        let left = act(Move(Local(Left, ByChar)));
        let sel_right = act(Select(Resize(Local(Right, ByChar))));
        let m3 =
          List.fold(
            [left, left, left, sel_right, sel_right, sel_right],
            ~init=m2,
            ~f=apply,
          );
        let m4 = apply(m3, act(Paste("baz")));
        check(
          string,
          "only the selected characters are replaced",
          "let foobar = 1 in foobaz",
          text_of(m4),
        );
        check(int, "the paste is one undo entry", n2 + 1, undo_len(m4));
        let m5 = apply(m4, undo);
        check(string, "undo restores the word", t2, text_of(m5));
        let m6 = apply(m5, redo);
        check(
          string,
          "redo pastes again",
          "let foobar = 1 in foobaz",
          text_of(m6),
        );
      },
    ),
    test_case(
      "unpinning is an undo step, and undoing it re-pins without touching the code",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, pin);
        check(bool, "pinned", true, pinned(m2));
        check(int, "pinning pushed an entry", 2, undo_len(m2));
        let m3 = apply(m2, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m3));
        check(int, "unpinning pushed an entry", 3, undo_len(m3));
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo restores the pin and the focus that came with it",
          true,
          Language.Sample.Focus.equal(focus_of(m4), focus_of(m2)),
        );
        check(string, "and leaves the code alone", t1, text_of(m4));
        let m5 = apply(m4, redo);
        check(bool, "redo unpins again", false, pinned(m5));
        check(string, "still leaving the code alone", t1, text_of(m5));
      },
    ),
    test_case(
      "re-pinning to a different call is an undo step; undo restores the first pin",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let other: Language.CallStack.t = [
          {
            id: Haz3lcore.Id.mk(),
            name: Some("g"),
            fn_def_id: None,
          },
        ];
        let m2 = apply(m1, pin);
        let m3 = apply(m2, focus_action(TogglePin(other)));
        check(int, "re-pin pushed an entry", 3, undo_len(m3));
        check(
          bool,
          "pin changed",
          false,
          Language.Sample.Focus.equal(focus_of(m3), focus_of(m2)),
        );
        let m4 = apply(m3, undo);
        check(
          bool,
          "undo restores the first pin",
          true,
          Language.Sample.Focus.equal(focus_of(m4), focus_of(m2)),
        );
        check(
          string,
          "and leaves the code alone",
          text_of(m1),
          text_of(m4),
        );
      },
    ),
    test_case(
      "Capture while pinned is a real focus move but not an undo step",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let m2 = apply(m1, pin);
        let capture: Language.Sample.Capture.t = {
          probe_id: Haz3lcore.Id.mk(),
          time: 1.0,
          seq: 7,
          call_stack,
          step_start: 0,
          step_end: 1,
        };
        let m3 = apply(m2, focus_action(Capture(capture, None)));
        check(
          bool,
          "focus changed",
          false,
          Language.Sample.Focus.equal(focus_of(m3), focus_of(m2)),
        );
        check(bool, "still pinned", true, pinned(m3));
        check(int, "pushed nothing", undo_len(m2), undo_len(m3));
      },
    ),
    test_case(
      "pin via Probe(Pin) then Reset: undo twice unpins and leaves the code alone",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let m2 =
          apply(
            m1,
            Globals(
              ActiveEditor(Probe(Pin(call_stack, Haz3lcore.Id.mk()))),
            ),
          );
        check(bool, "pinned", true, pinned(m2));
        let m3 = apply(m2, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m3));
        let m4 = apply(m3, undo);
        check(bool, "first undo re-pins", true, pinned(m4));
        let m5 = apply(m4, undo);
        check(bool, "second undo unpins", false, pinned(m5));
        check(string, "code untouched", text_of(m1), text_of(m5));
      },
    ),
    test_case(
      "undo after pinning unpins; focus moves are not undo steps",
      `Quick,
      () => {
        let m1 = apply(mk_model(), insert("1"));
        let t1 = text_of(m1);
        let m2 = apply(m1, focus_action(SetIndex(0)));
        let m3 = apply(m2, focus_action(Reset));
        check(int, "focus moves pushed nothing", 1, undo_len(m3));
        let m4 = apply(m3, pin);
        let m5 = apply(m4, undo);
        check(bool, "undo unpins", false, pinned(m5));
        check(string, "and leaves the code alone", t1, text_of(m5));
      },
    ),
    test_case(
      "probe actions that only change global settings are not undo steps",
      `Quick,
      () => {
        let m1 = with_probe();
        let n = undo_len(m1);
        let m2 = apply(m1, probe_local(m1, ChangeLength(0, 40)));
        let m3 = apply(m2, probe_local(m2, ToggleWindowMode));
        let m4 = apply(m3, probe_local(m3, ResetSettings));
        check(int, "pushed nothing", n, undo_len(m4));
      },
    ),
    test_case(
      "Shift+Esc to unpin leaves one undo step, which re-pins",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, pin);
        /* the Shift+Esc handler's two dispatches */
        let m3 = apply(m2, probe_local(m2, ResetSettings));
        let m4 = apply(m3, focus_action(Reset));
        check(bool, "unpinned", false, pinned(m4));
        check(int, "one step", undo_len(m2) + 1, undo_len(m4));
        check(bool, "one undo re-pins", true, pinned(apply(m4, undo)));
      },
    ),
    test_case(
      "a probe action that changes the probe is an undo step",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, probe_local(m1, ToggleAutoRich));
        check(int, "pushed an entry", undo_len(m1) + 1, undo_len(m2));
        check(
          string,
          "undo restores the probe",
          probe_model(m1),
          probe_model(apply(m2, undo)),
        );
      },
    ),
    test_case(
      "SetModel on an ephemeral probe is an undo step only if it changes the probe",
      `Quick,
      () => {
        let m1 = with_probe();
        let changed = probe_updated(m1, ToggleAutoRich);
        let before = Page.Update.get_editor(m1.current);
        let z = before.editor.state.zipper;
        /* turn the manual probe into an ephemeral (auto-probe) one */
        let (id, entry) = List.hd_exn(z.refractors.manuals);
        let zipper = {
          ...z,
          refractors: {
            ...z.refractors,
            manuals: [],
            multis: {
              ...z.refractors.multis,
              ephemerals: Haz3lcore.Id.Map.singleton(id, entry),
            },
          },
        };
        let before = {
          ...before,
          editor: {
            ...before.editor,
            state: {
              ...before.editor.state,
              zipper,
            },
          },
        };
        check(
          bool,
          "same model: no step",
          false,
          model_step_historic(before, Probe, entry.model),
        );
        check(
          bool,
          "changed model: a step",
          true,
          model_step_historic(before, Probe, changed),
        );
      },
    ),
    test_case(
      "SetModel on a syntax projector is an undo step only if it changes the model",
      `Quick,
      () => {
        /* recalculate so the syntax cache sees the new projector */
        let m1 =
          apply(
            apply(mk_model(), insert("1")),
            Globals(ActiveEditor(Project(SetIndicated(Specific(Fold))))),
          )
          |> History.Update.calculate(
               ~schedule_action=_ => (),
               ~is_edited=true,
               ~dynamics=false,
             );
        let before = Page.Update.get_editor(m1.current);
        let id = List.hd_exn(before.editor.syntax.projector_list);
        let model =
          Haz3lcore.Id.Map.find_exn(before.editor.syntax.projectors, id).
            model;
        check(
          bool,
          "same model: no step",
          false,
          model_step_historic(before, Fold, model),
        );
        check(
          bool,
          "changed model: a step",
          true,
          model_step_historic(before, Fold, model ++ " "),
        );
      },
    ),
    test_case(
      "Undo clears transient TyDi and LLM buffers captured on the undo stack",
      `Quick,
      () => {
        let calc = m => {
          CodeWithStatics.StaticsDebounce.force_on_next := true;
          History.Update.calculate(
            ~schedule_action=_ => (),
            ~is_edited=true,
            ~dynamics=false,
            m,
          );
        };
        /* Populate a TyDi unparsed buffer ("obar") after typing `let foobar = 1 in fo`. */
        let m1 =
          apply(
            apply(
              apply(
                mk_model(),
                Globals(ActiveEditor(Paste("let foobar = 1 in "))),
              ),
              insert("f"),
            ),
            insert("o"),
          )
          |> calc;
        let z1 = Page.Update.get_editor(m1.current).editor.state.zipper;
        check(
          bool,
          "TyDi buffer populated before next edit",
          true,
          Haz3lcore.Selection.is_buffer(z1.selection),
        );
        /* Next edit pushes m1 (with its buffer) onto undo_stack. */
        let m2 = apply(m1, insert("b")) |> calc;
        /* Undo must not leave the captured buffer active in the restored state. */
        let m3 = apply(m2, undo);
        let z3 = Page.Update.get_editor(m3.current).editor.state.zipper;
        check(
          bool,
          "Undo clears captured TyDi buffer",
          false,
          Haz3lcore.Selection.is_buffer(z3.selection),
        );
        /* Also check parsed (LLM) buffer does not return after Undo. */
        let m_llm =
          apply(
            mk_model(),
            Globals(ActiveEditor(Buffer(Set(LLM("1 + 2"))))),
          );
        let z_llm = Page.Update.get_editor(m_llm.current).editor.state.zipper;
        check(
          bool,
          "LLM parsed buffer active",
          true,
          Haz3lcore.Selection.is_buffer(z_llm.selection),
        );
        let m_after_edit = apply(m_llm, insert("x"));
        let m_undone_llm = apply(m_after_edit, undo);
        let z_undone_llm =
          Page.Update.get_editor(m_undone_llm.current).editor.state.zipper;
        check(
          bool,
          "Undo clears captured LLM buffer",
          false,
          Haz3lcore.Selection.is_buffer(z_undone_llm.selection),
        );
      },
    ),
    test_case(
      "Buffer.set_tydi_buffer clears stale unparsed buffer when TyDi returns None",
      `Quick,
      () => {
        let z0 =
          Option.value_exn(Haz3lcore.Parser.to_zipper(~root=Exp, "1"));
        let z_buf =
          Haz3lcore.Zipper.set_buffer(
            z0,
            ~mode=Unparsed,
            ~content=
              Haz3lcore.Parser.to_segment(~root=Exp, "stale")
              |> Option.value(~default=[]),
          );
        check(
          bool,
          "unparsed buffer initially set",
          true,
          Haz3lcore.Selection.is_buffer(z_buf.selection),
        );
        let z_cleared = Haz3lcore.Buffer.set_tydi_buffer(None, z_buf);
        check(
          bool,
          "stale unparsed buffer cleared when TyDi returns None",
          false,
          Haz3lcore.Selection.is_buffer(z_cleared.selection),
        );
      },
    ),
    test_case(
      "older undo entries compact derived caches and rebuild cleanly on deep undo/redo",
      `Quick,
      () => {
        let calc = m => {
          CodeWithStatics.StaticsDebounce.force_on_next := true;
          History.Update.calculate(
            ~schedule_action=_ => (),
            ~is_edited=true,
            ~dynamics=false,
            m,
          );
        };
        let m0 = mk_model() |> calc;
        let m15 =
          List.init(15, ~f=i => insert(string_of_int(i mod 10)))
          |> List.fold_left(~init=m0, ~f=(m, a) => apply(m, a) |> calc);
        check(int, "15 undo entries", 15, undo_len(m15));
        let top_ed =
          Page.Update.get_editor(List.hd_exn(m15.undo_stack).model.state);
        check(
          bool,
          "most recent undo entry stays warm",
          false,
          phys_equal(top_ed.editor.syntax, Haz3lcore.CachedSyntax.empty_old),
        );
        let old_ed =
          Page.Update.get_editor(
            List.nth_exn(m15.undo_stack, 10).model.state,
          );
        check(
          bool,
          "older undo entry compacted syntax cache",
          true,
          phys_equal(old_ed.editor.syntax, Haz3lcore.CachedSyntax.empty_old),
        );
        check(
          bool,
          "older undo entry compacted statics cache",
          true,
          phys_equal(old_ed.statics, Haz3lcore.CachedStatics.empty),
        );
        /* Undo 12 steps back across the warm boundary, calculating each step
           without forcing debounce manually (compacted syntax must trigger
           immediate rebuild even when debounced). */
        let m_undone =
          List.init(12, ~f=_ => undo)
          |> List.fold_left(
               ~init=m15,
               ~f=(m, a) => {
                 let m' = apply(m, a);
                 History.Update.calculate(
                   ~schedule_action=_ => (),
                   ~is_edited=true,
                   ~dynamics=false,
                   m',
                 );
               },
             );
        check(
          string,
          "text restored after 12 undos",
          "012",
          text_of(m_undone),
        );
        let ed_undone = Page.Update.get_editor(m_undone.current);
        check(
          bool,
          "syntax rebuilt on compacted restore",
          false,
          ed_undone.editor.syntax.old,
        );
        check(
          bool,
          "statics rebuilt on compacted restore",
          false,
          Haz3lcore.Id.Map.is_empty(ed_undone.statics.info_map),
        );
        /* Also verify calculate(~is_edited=false) rebuilds a compacted cell
           (as happens when switching to another compacted slide after deep undo). */
        let compacted_cell =
          CellEditor.Model.compact(CellEditor.Model.mk(ed_undone.editor));
        let rebuilt_cell =
          CellEditor.Update.calculate(
            ~settings=m_undone.current.globals.settings.core,
            ~is_edited=false,
            ~queue_worker=None,
            ~stitch=Fn.id,
            compacted_cell,
          );
        check(
          bool,
          "compacted cell rebuilds syntax even with is_edited=false",
          false,
          rebuilt_cell.editor.editor.syntax.old,
        );
        check(
          bool,
          "compacted cell rebuilds statics even with is_edited=false",
          false,
          Haz3lcore.Id.Map.is_empty(rebuilt_cell.editor.statics.info_map),
        );
        check(
          bool,
          "mark_old preserves phys_equal on CachedSyntax.empty_old",
          true,
          phys_equal(
            Haz3lcore.CachedSyntax.mark_old(Haz3lcore.CachedSyntax.empty_old),
            Haz3lcore.CachedSyntax.empty_old,
          ),
        );
        /* Redo 12 steps forward back to the 15-digit text. */
        let m_redone =
          List.init(12, ~f=_ => redo)
          |> List.fold_left(
               ~init=m_undone,
               ~f=(m, a) => {
                 let m' = apply(m, a);
                 History.Update.calculate(
                   ~schedule_action=_ => (),
                   ~is_edited=true,
                   ~dynamics=false,
                   m',
                 );
               },
             );
        check(
          string,
          "text restored after 12 redos",
          "012345678901234",
          text_of(m_redone),
        );
      },
    ),
  ],
);
