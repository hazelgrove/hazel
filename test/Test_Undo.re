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
    (~drag=?, model: History.Model.t, a: Haz3lcore.ProbeProj.action)
    : Page.Update.t =>
  Globals(
    ActiveEditor(
      Project(SetModel(0, Probe, probe_updated(model, a), drag)),
    ),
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
    Project(SetModel(0, kind, new_model, None)),
    before,
    Updated.return(before),
  ).
    historic;

let probe = (m: History.Model.t): Haz3lcore.ProbeProj.probe_model =>
  Haz3lcore.ProbeProj.probe_model_of_sexp(
    Sexplib.Sexp.of_string(probe_model(m)),
  );

/* The drawer's sizes, and what gives a model one of them. */
type size =
  | Rows
  | Width(Haz3lcore.ProbeProj.DrawerWidth.owner);
let resize = (m: History.Model.t, size, n: int): Haz3lcore.ProbeProj.action =>
  switch (size) {
  | Rows => Haz3lcore.ProbeProj.DrawerHeight.resize(probe(m), n)
  | Width(owner) =>
    Haz3lcore.ProbeProj.DrawerWidth.resize(probe(m), owner, n)
  };

/* A drag through these sizes. A move marked as early comes before the render
   that the last one asked for. */
let drag_through =
    (m: History.Model.t, size, moves: list((bool, int))): History.Model.t => {
  let id = Haz3lcore.Id.mk();
  let (_, last) =
    List.fold(
      moves,
      ~init=(m, m),
      ~f=((rendered, now), (early, n)) => {
        let rendered = early ? rendered : now;
        let action = probe_local(~drag=id, rendered, resize(m, size, n));
        (rendered, apply(now, action));
      },
    );
  last;
};
let drag = (m, size, sizes) =>
  drag_through(m, size, List.map(sizes, ~f=n => (false, n)));

/* What someone does to a probe, and undo. */
type step =
  | Drag(size, list((bool, int)))
  | Key(size, int)
  | Do(Haz3lcore.ProbeProj.action)
  | Undo
  | Redo;

let show_step = {
  let show_size =
    fun
    | Rows => "rows"
    | Width(Probe) => "width"
    | Width(Sample(id)) => sprintf("width of %d", id);
  fun
  | Drag(size, moves) =>
    sprintf(
      "drag %s:%s",
      show_size(size),
      String.concat(
        List.map(moves, ~f=((early, n)) =>
          sprintf(" %d%s", n, early ? "!" : "")
        ),
      ),
    )
  | Key(size, n) => sprintf("%s to %d", show_size(size), n)
  | Do(a) => Haz3lcore.ProbeProj.show_action(a)
  | Undo => "undo"
  | Redo => "redo";
};

let gen_step: QCheck.Gen.t(step) = {
  open QCheck.Gen;
  let sized = f =>
    oneof([
      map(n => f(Rows, n), 12 -- 17),
      map(n => f(Width(Probe), n), 78 -- 82),
      map2((id, n) => f(Width(Sample(id)), n), 1 -- 2, 78 -- 82),
    ]);
  let key = oneof_list(["", "0", "1"]);
  oneof_weighted([
    (
      4,
      map2(
        (size, moves) => Drag(size, moves),
        oneof_list([Rows, Width(Probe), Width(Sample(1))]),
        list_size(1 -- 5, pair(bool, oneof([12 -- 17, 78 -- 82]))),
      ),
    ),
    (2, sized((size, n) => Key(size, n))),
    (3, map2((k, b) => Do(SetFold(k, b)), key, bool)),
    (1, map2((k, n) => Do(ShowItems(k, n)), key, 1 -- 3)),
    (1, return(Do(ToggleAutoRich))),
    (1, return(Do(ResetSettings))),
    (4, return(Undo)),
    (2, return(Redo)),
  ]);
};

/* The states before and after the one shown, the nearest first. */
type timeline = {
  past: list(string),
  now: string,
  future: list(string),
};

/* Undo and redo go through the states that each thing done left, where a drag
   is one thing done, and one that changes nothing is none. */
let undo_is_a_list_of_states =
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="undo and redo go through what each action left",
      ~count=150,
      QCheck.make(
        ~print=
          steps => String.concat(~sep="\n", List.map(steps, ~f=show_step)),
        ~shrink=QCheck.Shrink.list,
        QCheck.Gen.(list_size(1 -- 12, gen_step)),
      ),
      steps => {
        let m0 = with_probe();
        let base = undo_len(m0);
        let act = (m, { past, now, _ } as t, m') => {
          let now' = probe_model(m');
          let changed = !String.equal(now, now');
          /* a drag that comes back has changed something meanwhile, and there
             is nothing to redo after a change */
          let future = redo_len(m') < redo_len(m) ? [] : t.future;
          (
            m',
            changed
              ? {
                past: [now, ...past],
                now: now',
                future: [],
              }
              : {
                ...t,
                future,
              },
          );
        };
        let take = ((m, t), step) =>
          switch (step, t) {
          | (Undo, { past: [before, ...past], now, future }) => (
              apply(m, undo),
              {
                past,
                now: before,
                future: [now, ...future],
              },
            )
          | (Redo, { past, now, future: [after, ...future] }) => (
              apply(m, redo),
              {
                past: [now, ...past],
                now: after,
                future,
              },
            )
          | (Undo | Redo, _) => (m, t)
          | (Drag(size, moves), _) =>
            act(m, t, drag_through(m, size, moves))
          | (Key(size, n), _) =>
            act(m, t, apply(m, probe_local(m, resize(m, size, n))))
          | (Do(a), _) => act(m, t, apply(m, probe_local(m, a)))
          };
        let agrees = ((m, t)) =>
          String.equal(probe_model(m), t.now)
          && undo_len(m) == base
          + List.length(t.past)
          && redo_len(m) == List.length(t.future);
        let start = (
          m0,
          {
            past: [],
            now: probe_model(m0),
            future: [],
          },
        );
        let (last, ok) =
          List.fold(
            steps,
            ~init=(start, true),
            ~f=((at, ok), step) => {
              let at = take(at, step);
              (at, ok && agrees(at));
            },
          );
        /* and all the way back */
        let rec back = ((_, t) as at) =>
          agrees(at) && (List.is_empty(t.past) || back(take(at, Undo)));
        ok && back(last);
      },
    ),
  );

let tests = (
  "Undo",
  [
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
      "undo keeps the current font metrics",
      `Quick,
      () => {
        /* On load a slide's default is applied (historic) before the font
           is first measured, so the undo entry holds placeholder metrics */
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let fm: FontMetrics.t = {
          row_height: 25.,
          col_width: 10.4,
        };
        let m2 = apply(m1, Globals(SetFontMetrics(fm)));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the measured font",
          true,
          FontMetrics.equal(m3.current.globals.font_metrics, fm),
        );
        /* Re-measure (e.g. zoom) while undone: redo keeps the new metrics,
           not the ones the redo entry was taken with */
        let fm2: FontMetrics.t = {
          row_height: 30.,
          col_width: 12.,
        };
        let m4 = apply(m3, Globals(SetFontMetrics(fm2)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept the re-measured font",
          true,
          FontMetrics.equal(m5.current.globals.font_metrics, fm2),
        );
      },
    ),
    test_case(
      "undo and redo keep the held modifier keys",
      `Quick,
      () => {
        /* Cmd+Z runs with Cmd held; the snapshot was taken with it up */
        let m0 = mk_model();
        let m1 = apply(m0, insert("1"));
        let m2 = apply(m1, Globals(SetMetaDown(true)));
        let m3 = apply(m2, undo);
        check(bool, "undo kept Cmd held", true, m3.current.globals.meta_down);
        /* Redo from the command palette, with Cmd released; the redo entry
           was taken with it held */
        let m4 = apply(m3, Globals(SetMetaDown(false)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept Cmd released",
          false,
          m5.current.globals.meta_down,
        );
      },
    ),
    test_case(
      "undo keeps the visible rows within the same editor",
      `Quick,
      () => {
        let rows = (first, last): Globals.VisibleRows.t => {
          first,
          last,
        };
        let m0 =
          apply(mk_model(), Globals(UpdateVisibleRows(rows(0, 40))));
        let m1 = apply(m0, insert("1"));
        /* Scroll down: the snapshot still holds the old range */
        let m2 = apply(m1, Globals(UpdateVisibleRows(rows(30, 70))));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the scrolled range",
          true,
          Option.equal(
            Globals.VisibleRows.equal,
            m3.current.globals.visible_rows,
            Some(rows(30, 70)),
          ),
        );
      },
    ),
    test_case(
      "undo into another editor resets the visible rows",
      `Quick,
      () => {
        /* The live range belongs to the current slide; a restored state
           showing a different slide has it re-measured */
        let rows = (first, last): Globals.VisibleRows.t => {
          first,
          last,
        };
        let key = (m: History.Model.t) =>
          Editors.Model.editor_key(m.current.editors);
        let m0 =
          apply(mk_model(), Globals(UpdateVisibleRows(rows(0, 40))));
        /* Adding a slide is undoable and switches to the new slide */
        let m1 = apply(m0, Editors(Scratch(AddSlide)));
        check(
          bool,
          "switched to another slide",
          true,
          !String.equal(key(m1), key(m0)),
        );
        let m2 = apply(m1, Globals(UpdateVisibleRows(rows(30, 70))));
        let m3 = apply(m2, undo);
        check(
          string,
          "undo went back to the first slide",
          key(m0),
          key(m3),
        );
        check(
          bool,
          "undo reset the range",
          true,
          Option.is_none(m3.current.globals.visible_rows),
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
      "Focusing a probe moves the caret to it and is no undo step",
      `Quick,
      () => {
        let m0 = apply(with_probe(), insert("+ 2"));
        let zipper = (m: History.Model.t) =>
          Page.Update.get_editor(m.current).editor.state.zipper;
        let (probe, _) = List.hd_exn(zipper(m0).refractors.manuals);
        let on_probe = m =>
          Haz3lcore.Indicated.index(zipper(m))
          |> Option.exists(~f=Haz3lcore.Id.equal(probe));
        check(bool, "the caret starts elsewhere", false, on_probe(m0));
        let m1 =
          apply(
            m0,
            Globals(ActiveEditor(Project(Focus(0, Probe, None)))),
          );
        check(bool, "then on the probe", true, on_probe(m1));
        check(int, "with no new undo step", undo_len(m0), undo_len(m1));
      },
    ),
    test_case(
      "undo and redo return the keyboard focus to the probe",
      `Quick,
      () => {
        module Js = Js_of_ocaml.Js;
        let element = (cls, fields) => {
          let has = c => Js.bool(String.equal(Js.to_string(c), cls));
          let class_list =
            Js.Unsafe.obj([|
              ("contains", Js.Unsafe.inject(Js.wrap_callback(has))),
            |]);
          Js.Unsafe.obj(
            Array.of_list([
              ("classList", Js.Unsafe.inject(class_list)),
              ...fields,
            ]),
          );
        };
        let focuses = ref(0);
        let probe =
          element(
            "live-offside",
            [
              ("id", Js.Unsafe.inject(Js.string("the-probe"))),
              (
                "focus",
                Js.Unsafe.inject(Js.wrap_callback(() => incr(focuses))),
              ),
            ],
          );
        let fold =
          element(
            "fold-head",
            [("closest", Js.Unsafe.inject(Js.wrap_callback(_ => probe)))],
          );
        let elsewhere = element("sidebar", []);
        /* another cell that draws the probe is before the selected one */
        let double = element("live-offside", []);
        let by_id = _ => double;
        let find = selector =>
          String.equal(
            Js.to_string(selector),
            ".code-editor.selected [id='the-probe']",
          )
            ? probe : Js.Unsafe.inject(Js.null);
        let focus_on = el =>
          Js.Unsafe.set(FakePage.document(), "activeElement", el);
        /* an action with the focus on [from]; the next render finds it on
           [now], and focuses the probe this many times */
        let act = (~from, ~now, m, action) => {
          focus_on(from);
          let m = apply(m, action);
          focus_on(now);
          focuses := 0;
          ignore(Haz3lcore.FocusEffect.execute(): bool);
          (m, focuses^);
        };
        let m0 = with_probe();
        FakePage.with_props(
          FakePage.document(),
          [
            ("activeElement", Js.Unsafe.inject(Js.null)),
            ("getElementById", Js.Unsafe.inject(Js.wrap_callback(by_id))),
            ("querySelector", Js.Unsafe.inject(Js.wrap_callback(find))),
          ],
          () => {
            let on = (msg, from) => {
              let step = probe_local(m0, SetFold("0", false));
              let (m1, _) = act(~from, ~now=from, m0, step);
              check(int, msg ++ ": a step", undo_len(m0) + 1, undo_len(m1));
              let (_, n) = act(~from=elsewhere, ~now=elsewhere, m1, undo);
              check(int, msg ++ ": undo focuses the probe", 1, n);
              let (_, n) = act(~from=elsewhere, ~now=fold, m1, undo);
              check(int, msg ++ ": but leaves its fold the focus", 0, n);
              let (m3, _) = act(~from=probe, ~now=probe, m1, undo);
              let (_, n) = act(~from=elsewhere, ~now=elsewhere, m3, redo);
              check(int, msg ++ ": redo focuses the probe", 1, n);
            };
            on("from the probe", probe);
            on("from its fold", fold);
          },
        );
      },
    ),
    test_case(
      "a drag of a probe drawer's sizes is one undo step",
      `Quick,
      () => {
        let m0 = with_probe();
        let steps = undo_len;
        let sizes = m => (
          probe(m).drawer_rows,
          probe(m).drawer_width,
          probe(m).sample_widths,
        );
        let check_sizes =
          check(triple(option(int), option(int), list(pair(int, int))));
        let m1 = drag(m0, Rows, [14, 13, 12]);
        check(int, "the edge", steps(m0) + 1, steps(m1));
        let m2 = drag(m1, Width(Probe), [60, 50]);
        check(int, "then the width", steps(m1) + 1, steps(m2));
        check_sizes("both", (Some(12), Some(50), []), sizes(m2));
        let m3 = drag(m2, Width(Sample(7)), [40, 30]);
        check(int, "then a sample's width", steps(m2) + 1, steps(m3));
        check_sizes("all", (Some(12), Some(50), [(7, 30)]), sizes(m3));
        let u = apply(m3, undo);
        check_sizes("undo", (Some(12), Some(50), []), sizes(u));
        let u = apply(u, undo);
        check_sizes("again", (Some(12), None, []), sizes(u));
        /* through the default height, and back */
        let back = drag(m0, Rows, [14, 15, 16, 20, 15]);
        check(int, "back where it began", steps(m0), steps(back));
        check_sizes("no size", (None, None, []), sizes(back));
        let back = drag(m2, Width(Sample(7)), [40, 50]);
        check(int, "a sample too", steps(m2), steps(back));
        check_sizes("without its own", sizes(m2), sizes(back));
        /* two moves before a render: the second acts on the model from before
           the first */
        let id = Haz3lcore.Id.mk();
        let twice =
          List.fold([14, 15], ~init=m0, ~f=(m, n) =>
            apply(m, probe_local(~drag=id, m0, resize(m0, Rows, n)))
          );
        check(int, "back within a frame", steps(m0), steps(twice));
        /* a key while the button is held */
        let held =
          List.fold(
            [
              (Some(id), resize(m0, Rows, 12)),
              (None, SetFold("0", true)),
              (Some(id), resize(m0, Rows, 11)),
            ],
            ~init=m0,
            ~f=(m, (drag, a)) =>
            apply(m, probe_local(~drag?, m, a))
          );
        let u = apply(held, undo);
        check(
          pair(option(int), int),
          "undo the rest of the drag, but not the fold",
          (Some(12), 1),
          (probe(u).drawer_rows, List.length(probe(u).folds)),
        );
        let u = apply(u, undo);
        check(
          pair(option(int), int),
          "then the fold",
          (Some(12), 0),
          (probe(u).drawer_rows, List.length(probe(u).folds)),
        );
        let reset = apply(m3, probe_local(m3, ResetSettings));
        check_sizes("Shift+Escape", (None, None, []), sizes(reset));
        check_sizes("undone", sizes(m3), sizes(apply(reset, undo)));
      },
    ),
    undo_is_a_list_of_states,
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
  ],
);
