open Alcotest;
open Web;

/* Integration tests for the page-level undo/redo mechanics in History.re.
 * These drive History.Update.update with real page actions, the same code
 * path the UI uses (Globals(ActiveEditor(_)) for edits, Globals(Undo/Redo)
 * for history navigation). */

let saved_scratch = settings => {
  let (default_current, slides) = Lazy.force(Init.startup).scratch;
  let default_names = List.map(~f=fst, slides);
  ScratchMode.Persist.load_all(
    "scratch",
    ~settings,
    ~default_names,
    ~default_current,
  );
};

let mk_model =
    (~autoprobe=?, ~tail_probe=true, ~scratch=?, ()): History.Model.t => {
  let globals = Globals.Model.init();
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      autoprobe_mode:
        Option.value(autoprobe, ~default=globals.settings.autoprobe_mode),
      tail_probe,
    },
  };
  let scratch =
    Option.value_or_thunk(scratch, ~default=() =>
      saved_scratch(globals.settings.core)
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
/* The call is never checked against samples during update. */
let call: list(Haz3lcore.Id.t) = [Haz3lcore.Id.mk()];
let pin: Page.Update.t = focus_action(TogglePin(call));
let focus_of = (model: History.Model.t): Language.Sample.Focus.t =>
  Page.Update.get_editor(model.current).editor.state.zipper.refractors.
    sample_focus;
let pinned = (model: History.Model.t) =>
  Option.is_some(focus_of(model).pinned);

/* Probe UI actions */

/* "1" with a manual probe on it; placing one needs statics. */
let with_probe = (): History.Model.t => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  /* without the ⇓ tail probe: on "1" it would hold an ephemeral probe,
     which ToggleManual suppresses instead of placing a manual one */
  let m = mk_model(~tail_probe=false, ());
  let m =
    apply(m, insert("1"))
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
/* The first manual probe. */
let probe_projector = (model: History.Model.t): Haz3lcore.Piece.projector => {
  let z = Page.Update.get_editor(model.current).editor.state.zipper;
  let (id, entry: Haz3lcore.Refractors.entry) =
    List.hd_exn(z.refractors.manuals);
  Haz3lcore.ProjectorCore.mk(
    ~id,
    Probe,
    Haz3lcore.Piece.Secondary({
      id: Haz3lcore.Id.mk(),
      content: Whitespace(" "),
    }),
    entry.model,
  );
};
/* What a probe-local action on it makes the view send, perhaps in a drag. */
let probe_action =
    (~drag=?, model: History.Model.t, a: Haz3lcore.ProbeProj.action)
    : Haz3lcore.Action.t => {
  let p = probe_projector(model);
  let info =
    Haz3lcore.ProjectorInfo.mk_info(
      ~show_implicit_quantifiers=false,
      p,
      ~sample_focus=focus_of(model),
      ~statics=Language.Statics.Map.empty,
      ~dynamics=Language.Dynamics.Map.empty,
      ~elaborated=None,
    );
  let action =
    Haz3lcore.ProbeProj.sexp_of_action(a) |> Sexplib.Sexp.to_string;
  let local = () => ProjectorView.local_action(0, p, info, action);
  switch (drag) {
  | Some(id) => Haz3lcore.DragStep.within(id, local)
  | None => local()
  };
};
let probe_local = (~drag=?, model, a): Page.Update.t =>
  Globals(ActiveEditor(probe_action(~drag?, model, a)));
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

/* The drawer's sizes, and what sets one of them. */
type size =
  | Rows
  | Width(Haz3lcore.ProbeProj.DrawerWidth.owner);
let resize = (size, n: int): Haz3lcore.ProbeProj.action =>
  switch (size) {
  | Rows => SetDrawerRows(n)
  | Width(owner) => Haz3lcore.ProbeProj.DrawerWidth.resize(owner, n)
  };
/* As a drag does, on this render of the probe. */
let drag_to = (m: History.Model.t, size, n: int): Haz3lcore.ProbeProj.action =>
  switch (size) {
  | Rows => SetDrawerRows(n)
  | Width(owner) => Haz3lcore.ProbeProj.DrawerWidth.drag(probe(m), owner, n)
  };

/* The size that it has, set or not. */
let size_of = (m: History.Model.t, size): int =>
  switch (size) {
  | Rows => Haz3lcore.ProbeProj.DrawerHeight.cap(probe(m))
  | Width(owner) => Haz3lcore.ProbeProj.DrawerWidth.width(probe(m), owner)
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
        let action =
          probe_local(~drag=id, rendered, drag_to(rendered, size, n));
        (rendered, apply(now, action));
      },
    );
  last;
};
let drag = (m, size, sizes) =>
  drag_through(m, size, List.map(sizes, ~f=n => (false, n)));

/* What Shift+Esc on a probe does. */
let shift_escape = (m: History.Model.t): History.Model.t => {
  let model =
    Haz3lcore.ProbeProj.(sexp_of_probe_model(reset(probe(m))))
    |> Sexplib.Sexp.to_string;
  apply(m, Globals(ActiveEditor(Project(ResetModel(0, Probe, model)))));
};

/* What a key or a click does to a probe. */
type change =
  | Resize(size, int)
  | Do(Haz3lcore.ProbeProj.action)
  | Pin
  | ShiftEscape;

/* Of a drag: a move to a size, or a key meanwhile. A move marked as early
   comes before the render that the last one asked for. */
type held =
  | Move(bool, int)
  | Meanwhile(change)
  | UndoMeanwhile
  | RedoMeanwhile;

type step =
  | Drag(size, list(held))
  | Change(change)
  | Undo
  | Redo;

let show_step = {
  let show_size =
    fun
    | Rows => "rows"
    | Width(Probe) => "width"
    | Width(Sample(id)) => sprintf("width of %d", id);
  let show_change =
    fun
    | Resize(size, n) => sprintf("%s to %d", show_size(size), n)
    | Do(a) => Haz3lcore.ProbeProj.show_action(a)
    | Pin => "pin or unpin"
    | ShiftEscape => "Shift+Esc";
  let show_held =
    fun
    | Move(early, n) => sprintf("%d%s", n, early ? "!" : "")
    | Meanwhile(c) => "(" ++ show_change(c) ++ ")"
    | UndoMeanwhile => "(undo)"
    | RedoMeanwhile => "(redo)";
  fun
  | Drag(size, moves) =>
    sprintf(
      "drag %s: %s",
      show_size(size),
      String.concat(~sep=" ", List.map(moves, ~f=show_held)),
    )
  | Change(c) => show_change(c)
  | Undo => "undo"
  | Redo => "redo";
};

/* A list, or an item of one. */
let fold_key = (item: option(int)): Haz3lcore.ValueOutline.path =>
  switch (item) {
  | None => {
      up: [],
      part: Some(List),
    }
  | Some(nth) => {
      up: [
        {
          through: List,
          name: None,
          nth,
        },
      ],
      part: None,
    }
  };

let gen_step: QCheck.Gen.t(step) = {
  open QCheck.Gen;
  /* on both sides of the default, and of the sizes that others have */
  let near =
    fun
    | Rows => 12 -- 17
    | Width(_) => 78 -- 82;
  let size =
    oneof_list([Rows, Width(Probe), Width(Sample(1)), Width(Sample(2))]);
  let key =
    oneof_list([fold_key(None), fold_key(Some(0)), fold_key(Some(1))]);
  let change =
    oneof_weighted([
      (3, size >>= (size => map(n => Resize(size, n), near(size)))),
      (3, map2((k, b) => Do(SetFold(k, b)), key, bool)),
      (1, map2((k, n) => Do(ShowItems(k, n)), key, 1 -- 3)),
      (1, return(Do(ToggleAutoRich))),
      (2, return(Pin)),
      (2, return(ShiftEscape)),
    ]);
  let held = size =>
    oneof_weighted([
      (4, map2((early, n) => Move(early, n), bool, near(size))),
      (1, map(c => Meanwhile(c), change)),
      (1, return(UndoMeanwhile)),
      (1, return(RedoMeanwhile)),
    ]);
  oneof_weighted([
    (
      3,
      size
      >>= (
        size => map(ms => Drag(size, ms), list_size(1 -- 6, held(size)))
      ),
    ),
    (5, map(c => Change(c), change)),
    (3, return(Undo)),
    (2, return(Redo)),
  ]);
};

/* What undo restores of a probe; and what of it is seen, where a size that is
   not set is the usual one. */
type shown_state = {
  model: string,
  pin: bool,
  seen: Haz3lcore.ProbeProj.probe_model,
};
let state = (m: History.Model.t): shown_state => {
  model: probe_model(m),
  pin: pinned(m),
  seen: {
    ...probe(m),
    drawer_rows: Some(size_of(m, Rows)),
    drawer_width: Some(size_of(m, Width(Probe))),
  },
};

/* The states before and after the one shown, the nearest first; and whether
   the last step is that of the drag going on. */
type timeline = {
  past: list(shown_state),
  now: shown_state,
  future: list(shown_state),
  of_drag: bool,
};

/* Undo and redo go through the states that each thing done left. A key or a
   click is one, if it changes something. The moves of a drag are one, unless
   the last is back where it began; a key meanwhile ends that one. */
let after = (~move, t: timeline, now: shown_state): timeline =>
  if (Poly.equal(now, t.now)) {
    t;
  } else {
    switch (t.past) {
    | [before, ...past] when move && t.of_drag =>
      Poly.equal(before, now)
        ? {
          past,
          now,
          future: [],
          of_drag: false,
        }
        : {
          ...t,
          now,
          future: [],
        }
    | past => {
        past: [t.now, ...past],
        now,
        future: [],
        of_drag: move,
      }
    };
  };

/* A size set changes that size alone. */
let sets_only = (size, m, m'): bool => {
  let (a, b) = (probe(m), probe(m'));
  let others = (p: Haz3lcore.ProbeProj.probe_model, id) =>
    List.filter(p.sample_widths, ~f=((other, _)) => other != id)
    |> List.sort(~compare=Poly.compare);
  let kept =
    switch (size) {
    | Rows => {
        ...b,
        drawer_rows: a.drawer_rows,
      }
    | Width(Probe) => {
        ...b,
        drawer_width: a.drawer_width,
      }
    | Width(Sample(id)) =>
      Poly.equal(others(a, id), others(b, id))
        ? {
          ...b,
          sample_widths: a.sample_widths,
        }
        : b
    };
  Poly.equal(kept, a);
};

let undo_is_a_list_of_states =
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="undo and redo go through what each action left",
      ~count=300,
      QCheck.make(
        ~print=
          steps => String.concat(~sep="\n", List.map(steps, ~f=show_step)),
        ~shrink=QCheck.Shrink.list,
        QCheck.Gen.(list_size(1 -- 12, gen_step)),
      ),
      steps => {
        let m0 = with_probe();
        let base = undo_len(m0);
        let agree = ((m, t)) => {
          let ok =
            Poly.equal(state(m), t.now)
            && undo_len(m) == base
            + List.length(t.past)
            && redo_len(m) == List.length(t.future);
          let seen =
            switch (t.past) {
            | [before, ..._] =>
              !
                Poly.equal(
                  (before.seen, before.pin),
                  (t.now.seen, t.now.pin),
                )
            | [] => true
            };
          !seen
            ? QCheck.Test.fail_report("an undo step that shows nothing")
            : ok
                ? (m, t)
                : QCheck.Test.fail_reportf(
                    "%d undo steps for %d, %d redo steps for %d",
                    undo_len(m) - base,
                    List.length(t.past),
                    redo_len(m),
                    List.length(t.future),
                  );
        };
        let resized = (size, n, m, m') =>
          !sets_only(size, m, m')
            ? QCheck.Test.fail_report("it set another size as well")
            : size_of(m', size) == n
                ? m' : QCheck.Test.fail_report("it is not the size asked for");
        let change = ((m, t), c) => {
          let m' =
            switch (c) {
            | Resize(size, n) =>
              resized(
                size,
                n,
                m,
                apply(m, probe_local(m, resize(size, n))),
              )
            | Do(a) => apply(m, probe_local(m, a))
            | Pin => apply(m, pin)
            | ShiftEscape => shift_escape(m)
            };
          let t' = after(~move=false, t, state(m'));
          agree((m', t'));
        };
        let rec take = ((m, t) as at, step) =>
          switch (step, t) {
          | (Undo, { past: [now, ...past], _ }) =>
            agree((
              apply(m, undo),
              {
                past,
                now,
                future: [t.now, ...t.future],
                of_drag: false,
              },
            ))
          | (Redo, { future: [now, ...future], _ }) =>
            agree((
              apply(m, redo),
              {
                past: [t.now, ...t.past],
                now,
                future,
                of_drag: false,
              },
            ))
          | (Undo | Redo, _) => at
          | (Change(c), _) => change(at, c)
          | (Drag(size, moves), _) =>
            let drag = Haz3lcore.Id.mk();
            let (at, _) =
              List.fold(
                moves, ~init=(at, m), ~f=(((m, t) as at, rendered), held) =>
                switch (held) {
                | Meanwhile(c) =>
                  let (m, _) as at = change(at, c);
                  (at, m);
                | UndoMeanwhile =>
                  let (m, _) as at = take(at, Undo);
                  (at, m);
                | RedoMeanwhile =>
                  let (m, _) as at = take(at, Redo);
                  (at, m);
                | Move(early, n) =>
                  let rendered = early ? rendered : m;
                  let m' =
                    apply(
                      m,
                      probe_local(
                        ~drag,
                        rendered,
                        drag_to(rendered, size, n),
                      ),
                    );
                  /* one from an older render has what that had */
                  let m' = early ? m' : resized(size, n, m, m');
                  (agree((m', after(~move=true, t, state(m')))), rendered);
                }
              );
            let (m, t) = at;
            (
              m,
              {
                ...t,
                of_drag: false,
              },
            );
          };
        let start = (
          m0,
          {
            past: [],
            now: state(m0),
            future: [],
            of_drag: false,
          },
        );
        /* and all the way back */
        let rec back = ((_, t) as at) =>
          List.is_empty(t.past) || back(take(at, Undo));
        back(List.fold(steps, ~init=start, ~f=take));
      },
    ),
  );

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
          FontMetrics.equal(m3.current.globals.live.font_metrics, fm),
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
          FontMetrics.equal(m5.current.globals.live.font_metrics, fm2),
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
        check(
          bool,
          "undo kept Cmd held",
          true,
          m3.current.globals.live.meta_down,
        );
        /* Redo from the command palette, with Cmd released; the redo entry
           was taken with it held */
        let m4 = apply(m3, Globals(SetMetaDown(false)));
        let m5 = apply(m4, redo);
        check(
          bool,
          "redo kept Cmd released",
          false,
          m5.current.globals.live.meta_down,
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
          apply(
            mk_model(~autoprobe=All, ()),
            Globals(UpdateVisibleRows(Some(rows(0, 40)))),
          );
        let m1 = apply(m0, insert("1"));
        /* Scroll down: the snapshot still holds the old range */
        let m2 =
          apply(m1, Globals(UpdateVisibleRows(Some(rows(30, 70)))));
        let m3 = apply(m2, undo);
        check(
          bool,
          "undo kept the scrolled range",
          true,
          Option.equal(
            Globals.VisibleRows.equal,
            m3.current.globals.live.visible_rows,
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
          apply(
            mk_model(~autoprobe=All, ()),
            Globals(UpdateVisibleRows(Some(rows(0, 40)))),
          );
        /* Adding a slide is undoable and switches to the new slide */
        let m1 = apply(m0, Editors(Scratch(AddSlide)));
        check(
          bool,
          "switched to another slide",
          true,
          !String.equal(key(m1), key(m0)),
        );
        let m2 =
          apply(m1, Globals(UpdateVisibleRows(Some(rows(30, 70)))));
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
          Option.is_none(m3.current.globals.live.visible_rows),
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
        let m2 = apply(m1, pin);
        let m3 = apply(m2, focus_action(TogglePin([Haz3lcore.Id.mk()])));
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
          stack: call,
          is_call: false,
        };
        let m3 = apply(m2, focus_action(Capture(capture)));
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
        let m2 = apply(m1, Globals(ActiveEditor(Probe(Pin(call)))));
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
        let m2 = apply(m1, focus_action(MoveTo([])));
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
        let m4 = shift_escape(m3);
        check(int, "pushed nothing", n, undo_len(m4));
      },
    ),
    test_case(
      "Shift+Esc to unpin leaves one undo step, which re-pins",
      `Quick,
      () => {
        let m1 = with_probe();
        let m2 = apply(m1, pin);
        let m4 = shift_escape(m2);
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
        let changed =
          switch (probe_action(m1, ToggleAutoRich)) {
          | Project(SetModel(_, _, model, _)) => model
          | _ => fail("expected a new model")
          };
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
              let step =
                probe_local(m0, SetFold(fold_key(Some(0)), false));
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
        /* back in two steps, so that Shift+Esc has nothing to do */
        List.iter(
          [(Rows, 12, 15), (Width(Probe), 84, 80)],
          ~f=((size, n, usual)) => {
            let back = drag(drag(m0, size, [n]), size, [usual]);
            check(int, "two steps", steps(m0) + 2, steps(back));
            check_sizes("no trace", (None, None, []), sizes(back));
            check(
              int,
              "Shift+Esc",
              steps(back),
              steps(shift_escape(back)),
            );
          },
        );
        /* two moves before a render: the second acts on the model from before
           the first */
        let id = Haz3lcore.Id.mk();
        let twice =
          List.fold([14, 15], ~init=m0, ~f=(m, n) =>
            apply(m, probe_local(~drag=id, m0, resize(Rows, n)))
          );
        check(int, "back within a frame", steps(m0), steps(twice));
        /* a key while the button is held */
        let held =
          List.fold(
            [
              (Some(id), resize(Rows, 12)),
              (None, SetFold(fold_key(Some(0)), true)),
              (Some(id), resize(Rows, 11)),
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
        /* undo and redo while the button is held, back to a step of the drag:
           the next move is a step after it */
        let move = (m, n) =>
          apply(m, probe_local(~drag=id, m, resize(Rows, n)));
        let fold = m =>
          apply(m, probe_local(m, SetFold(fold_key(None), true)));
        List.iter(
          [
            ("undo", apply(fold(move(m0, 12)), undo)),
            ("redo", apply(apply(move(m0, 12), undo), redo)),
          ],
          ~f=((msg, back)) => {
            check(
              int,
              msg ++ ": at the drag's step",
              steps(m0) + 1,
              steps(back),
            );
            let on = move(back, 11);
            check(int, msg ++ ": a step more", steps(m0) + 2, steps(on));
            check_sizes(
              msg ++ ": back to where it was",
              (Some(12), None, []),
              sizes(apply(on, undo)),
            );
          },
        );
        let reset = shift_escape(m3);
        check_sizes("Shift+Escape", (None, None, []), sizes(reset));
        check_sizes("undone", sizes(m3), sizes(apply(reset, undo)));
      },
    ),
    undo_is_a_list_of_states,
    test_case(
      "from the pointer to undo: a drag of the drawer's edge is one step",
      `Quick,
      () => {
        let m0 = with_probe();
        let m = ref(apply(m0, probe_local(m0, SetDrawerMode(true))));
        let before = m^;
        let edge = () =>
          Test_ProbeDrawer.projector_node(
            ~inject=
              action => {
                m := apply(m^, Globals(ActiveEditor(action)));
                Ui_effect.Ignore;
              },
            probe_projector(m^),
            {
              ...Test_ProbeDrawer.(probe([tall_text(20)])),
              id: probe_projector(m^).id,
            },
          )
          |> Virtual_dom_test_helpers.Node_helpers.select_first_exn(
               ~selector=".drawer-edge",
             );
        Test_ProbeDrawer.drag_edge(edge, [140., 120., 100., 80., 50.]);
        check(option(int), "rows", Some(5), probe(m^).drawer_rows);
        check(int, "one step", undo_len(before) + 1, undo_len(m^));
        check(
          option(int),
          "undone",
          None,
          probe(apply(m^, undo)).drawer_rows,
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
  ],
);
