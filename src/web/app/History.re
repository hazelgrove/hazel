open Util;

let capped_undo_stack_size = 250;

/* An undo entry is one slide in a page model plus the focus to
   restore. Restoring one rebuilds the state's syntax (marked stale) and
   statics (missing), so entries drop them. The newest few keep their
   evaluation results, so undoing recent edits doesn't re-evaluate; older
   entries drop those too. */
let entries_with_results = 8;

let slim_editor = (e: Haz3lcore.Editor.t): Haz3lcore.Editor.t => {
  ...e,
  syntax: Lazy.force(CodeWithStatics.Model.stale_syntax),
};

/* Dropping results keeps what is shown without being calculated again: test
   results (EvalResult.Model.drop_results) and proof selections
   (StepperBase.Stepper.drop_caches). */
let slim_cell =
    (~drop_results: bool, c: CellEditor.Model.t): CellEditor.Model.t => {
  editor: {
    ...c.editor,
    statics: Haz3lcore.CachedStatics.empty,
    dynamics: drop_results ? Language.Dynamics.Map.empty : c.editor.dynamics,
  },
  result:
    drop_results
      ? EvalResult.Model.drop_results(c.result)
      : EvalResult.Model.ask_again(c.result),
};

/* Slim every editor and cell in the page through one mode-agnostic pass.
   Restoring an entry runs calculate on the active slide/exercise, which
   rebuilds stale syntax and empty statics from the zippers; non-current
   slides/exercises keep the placeholder until switched to, when their
   switch action triggers calculate (and, for dormant scratchpads,
   Persist.hydrate_current). */
let slim = (~drop_results=false, m: Page.Model.t): Page.Model.t => {
  ...m,
  editors:
    Editors.Model.map_editors(
      ~editor=slim_editor,
      ~cell=slim_cell(~drop_results),
      m.editors,
    ),
};

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type state = Page.Model.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type change =
    | Added
    | Deleted
    | Replaced
    | Renamed;

  /* An edit follows its slide through position changes. While that slide
     is absent only the inverse of the same layout step can bring it back. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type scope =
    | Slide(int)
    | Hidden(Haz3lcore.Id.t)
    | Layout({
        change,
        before: int,
        after: int,
        id: Haz3lcore.Id.t,
      });

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entry = {
    scope,
    state,
    focus: option(Haz3lcore.FocusEffect.snapshot),
    /* Only a removed slide has no live conversation to come back to. */
    removed: option((string, Agent.Persistent.t)),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(Updated.t(entry)),
    redo_stack: list(Updated.t(entry)),
  };

  let equal = phys_equal;

  let load = () => {
    current: Page.Store.load(),
    undo_stack: [],
    redo_stack: [],
  };

  let reset = () => {
    current: Page.Model.reset(),
    undo_stack: [],
    redo_stack: [],
  };
};

/* Push an entry onto an undo or redo stack. Pushing shifts every older entry
   down one place, so the one that lands at index entries_with_results drops
   its results; entries further down already have. The stack is then capped. */
let push_entry =
    (entry: Updated.t(Model.entry), stack: list(Updated.t(Model.entry)))
    : list(Updated.t(Model.entry)) =>
  [entry, ...stack]
  |> List.filteri(~f=(i, _) => i < capped_undo_stack_size)
  |> List.mapi(~f=(i, e: Updated.t(Model.entry)) =>
       i == entries_with_results
         ? {
           ...e,
           model: {
             ...e.model,
             state: slim(~drop_results=true, e.model.state),
           },
         }
         : e
     );

module Update = {
  open Updated;

  open Model;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Page.Update.t;

  let index = Editors.Model.current_index;
  let same_mode = (editors, e: Updated.t(entry)) =>
    EditorMode.equal(
      Editors.Model.mode_of(editors),
      Editors.Model.mode_of(e.model.state.editors),
    );

  /* Only the last action in this mode can be a layout action. Else
     find the latest edit of this slide, leaving the rest in order. */
  let take = (editors, stack) => {
    let here = index(editors);
    let latest = List.find(stack, ~f=same_mode(editors));
    ListUtil.find_with_rest(
      e =>
        if (!same_mode(editors, e)) {
          None;
        } else {
          switch (e.model.scope) {
          | Layout({ after, _ }) =>
            Option.some_if(
              after == here && Option.exists(latest, ~f=phys_equal(e)),
              e,
            )
          | Slide(i) => Option.some_if(i == here, e)
          | Hidden(_) => None
          };
        },
      stack,
    );
  };

  let scope = (action: t, from: Editors.Model.t, next) => {
    let before = index(from);
    let layout = change =>
      Layout({
        change,
        before,
        after: index(next),
        id: Id.mk(),
      });
    switch (action, from) {
    | (Editors(Scratch(AddSlide | AddDrvSlide)), _) => layout(Added)
    | (Editors(Scratch(RenameSlide)), _) => layout(Renamed)
    | (Editors(Scratch(DeleteSlide)), Scratch(m) | Documentation(m)) =>
      layout(List.length(m.scratchpads) == 1 ? Replaced : Deleted)
    | _ => Slide(before)
    };
  };

  let inverse = scope =>
    switch (scope) {
    | Layout({ change, before, after, id }) =>
      let change =
        switch (change) {
        | Added => Deleted
        | Deleted => Added
        | Renamed
        | Replaced => change
        };
      Layout({
        change,
        before: after,
        after: before,
        id,
      });
    | Slide(_)
    | Hidden(_) => scope
    };

  /* Insertion and removal shift the same indices in both directions of
     history. Layout steps themselves are replayed in order in each mode. */
  let move = (editors, scope, stack) =>
    switch (scope) {
    | Slide(_)
    | Hidden(_)
    | Layout({ change: Renamed, _ }) => stack
    | Layout({ change, before, after, id }) =>
      let moved = scope =>
        switch (scope, change) {
        | (Slide(i), Deleted | Replaced) when i == before => Hidden(id)
        | (Hidden(other), Added | Replaced) when Id.equal(id, other) =>
          Slide(after)
        | (Slide(i), Deleted) when i > before => Slide(i - 1)
        | (Slide(i), Added) when i >= after => Slide(i + 1)
        | _ => scope
        };
      List.map(stack, ~f=e =>
        if (same_mode(editors, e)) {
          {
            ...e,
            model: {
              ...e.model,
              scope: moved(e.model.scope),
            },
          };
        } else {
          e;
        }
      );
    };

  let restore_slide =
      (
        ~settings,
        prefix,
        scope,
        live: ScratchMode.Model.t,
        saved: ScratchMode.Model.t,
      )
      : ScratchMode.Model.t => {
    let slide = List.hd_exn(saved.scratchpads);
    let slides = live.scratchpads;
    let current = live.current;
    let here = List.nth_exn(slides, current);
    let put = s => {
      ...live,
      scratchpads: ListUtil.put_nth(current, s, slides),
    };
    switch (scope) {
    | Slide(_) =>
      put({
        ...slide,
        name: here.name,
      })
    | Layout({ change: Renamed, _ }) =>
      put({
        ...here,
        name: slide.name,
      })
    | Layout({ change: Replaced, _ }) => put(slide)
    | Layout({ change: Deleted, before, _ }) => {
        current: before,
        scratchpads: ListUtil.insert(slide, slides, before),
      }
    | Layout({ change: Added, before, _ }) =>
      ScratchMode.Persist.hydrate_current(
        ~settings,
        prefix,
        {
          current: before,
          scratchpads:
            Option.value_exn(ListUtil.remove_nth(current, slides)),
        },
      )
    | Hidden(_) => assert(false)
    };
  };

  let restore_editors = (from: state, entry: entry): Editors.Model.t => {
    let slides = restore_slide(~settings=from.globals.settings.core);
    switch (from.editors, entry.state.editors) {
    | (Scratch(m), Scratch(s)) =>
      Scratch(slides("scratch", entry.scope, m, s))
    | (Documentation(m), Documentation(s)) =>
      Documentation(slides("doc", entry.scope, m, s))
    | (Tutorial(m), Tutorial(s)) =>
      Tutorial(
        TutorialsMode.Model.put_current(
          m,
          TutorialsMode.Model.get_current(s),
        ),
      )
    | (Exercises(m), Exercises(s)) =>
      Exercises({
        ...m,
        exercises:
          ListUtil.put_nth(
            m.current,
            ExercisesMode.Model.get_current(s),
            m.exercises,
          ),
      })
    | (Config(m), Config(s)) =>
      Config({
        ...m,
        configs:
          ListUtil.put_nth(
            m.current,
            ConfigurationMode.Model.get_current_config(s),
            m.configs,
          ),
      })
    | _ => assert(false)
    };
  };

  let snapshot =
      (~scope, ~focus, ~next: Model.state, state: Model.state): Model.entry => {
    let (editors, removed) =
      Editors.Model.snapshot(~next=next.editors, state.editors);
    {
      scope,
      state:
        slim({
          ...state,
          editors,
        }),
      focus,
      removed,
    };
  };

  let navigate = (~schedule_action, ~focus, ~undo, model: Model.t) => {
    let (source, destination) =
      undo
        ? (model.undo_stack, model.redo_stack)
        : (model.redo_stack, model.undo_stack);
    let from = model.current;
    switch (take(from.editors, source)) {
    | None =>
      JsUtil.show_history_toast(undo ? "Nothing to undo" : "Nothing to redo");
      return_quiet(model);
    | Some(({ model: entry, _ } as x, rest)) =>
      Haz3lcore.FocusEffect.restore(entry.focus);
      WorkerClient.cancel();
      SampleAnchor.restore_focus();
      let editors = restore_editors(from, entry);
      let current =
        Page.Update.restore(
          ~schedule_action,
          ~from,
          ~removed=entry.removed,
          {
            ...entry.state,
            editors,
          },
        );
      let scope = inverse(entry.scope);
      let left = snapshot(~scope, ~focus, ~next=current, from);
      let rest = move(editors, scope, rest);
      let destination =
        push_entry(
          {
            ...x,
            model: left,
          },
          move(editors, scope, destination),
        );
      {
        ...x,
        model:
          Model.{
            current,
            undo_stack: undo ? rest : destination,
            redo_stack: undo ? destination : rest,
          },
      };
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let update =
      (
        ~import_log,
        ~get_log_and,
        ~schedule_action: t => unit,
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) => {
    let focus = Haz3lcore.FocusEffect.capture();
    switch (action) {
    | Globals(Undo) => navigate(~schedule_action, ~focus, ~undo=true, model)
    | Globals(Redo) => navigate(~schedule_action, ~focus, ~undo=false, model)
    | action =>
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      let editors = model.current.editors;
      let update = (undo_stack, redo_stack) => {
        ...current,
        model:
          Model.{
            current: current.model,
            undo_stack,
            redo_stack,
          },
      };
      switch (action) {
      | Globals(FinishImportAll(Some(_))) => update([], [])
      | _ when !current.historic => update(model.undo_stack, model.redo_stack)
      | Editors(Scratch(FinishImportScratchpad(Some(_)))) =>
        let keep =
          List.filter(~f=e =>
            !same_mode(editors, e)
            || !Poly.equal(e.model.scope, Slide(index(editors)))
          );
        update(keep(model.undo_stack), keep(model.redo_stack));
      | _ =>
        let scope = scope(action, editors, current.model.editors);
        /* An edit branches only its slide. A layout change branches only
           the mode's layout. The two directions share the same budget. */
        let branches = e =>
          same_mode(editors, e)
          && (
            switch (scope, e.model.scope) {
            | (Slide(i), Slide(j)) => i == j
            | (Layout(_), Layout(_)) => true
            | _ => false
            }
          );
        let redo =
          List.filter(model.redo_stack, ~f=e => !branches(e))
          |> List.take(_, capped_undo_stack_size - 1);
        let left =
          snapshot(~scope, ~focus, ~next=current.model, model.current);
        let undo =
          push_entry(
            {
              ...current,
              model: left,
            },
            move(editors, scope, model.undo_stack),
          )
          |> List.take(_, capped_undo_stack_size - List.length(redo));
        update(undo, move(editors, scope, redo));
      };
    };
  };

  let calculate =
      (
        ~schedule_action: t => unit,
        ~is_edited: bool,
        ~dynamics,
        model: Model.t,
      )
      : Model.t => {
    let current =
      model.current
      |> Page.Update.calculate(~schedule_action, ~is_edited, ~dynamics);
    /* Undo/redo depth for the Editor & Memory panel. Ordered after the calculate
       above, which syncs PerfMetrics' gating for this frame. */
    PerfMetrics.record_history(
      ~undo=model.undo_stack,
      ~redo=model.redo_stack,
    );
    {
      current,
      undo_stack: model.undo_stack,
      redo_stack: model.redo_stack,
    };
  };
};

module View = {
  let view =
      (~get_log_and, ~inject: Update.t => Ui_effect.t(unit), model: Model.t) => {
    Page.View.view(~get_log_and, ~inject, model.current);
  };
};
