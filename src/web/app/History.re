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

/* The snapshot holds just one slide. calculate rebuilds its missing
   syntax and statics from the zippers when it comes back on screen. */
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
   its results. Entries further down already have. */
let push_entry =
    (entry: Updated.t(Model.entry), stack: list(Updated.t(Model.entry))) =>
  ListUtil.update_nth(entries_with_results, [entry, ...stack], e =>
    {
      ...e,
      model: {
        ...e.model,
        state: slim(~drop_results=true, e.model.state),
      },
    }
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

  /* Only the top entry can be a fresh addition or rename. Forget it for
     good on the next step or departure, even if that step is later undone.
     A used replacement for the last slide must survive its return. */
  let advance = (~undo, stack: list(Updated.t(entry))) =>
    switch (stack) {
    | [e, ...rest] =>
      switch (e.model.scope) {
      | Layout({ change: Renamed, _ }) => rest
      | Layout({ change: Added, _ }) when undo => rest
      | Layout({ change: Deleted, _ }) when !undo => rest
      | Layout({ change: Replaced, before, after, id }) when undo =>
        let scope =
          Layout({
            change: Deleted,
            before,
            after,
            id,
          });
        [
          {
            ...e,
            model: {
              ...e.model,
              scope,
            },
          },
          ...rest,
        ];
      | _ => stack
      }
    | [] => stack
    };

  /* Both stacks are newest first. A deletion can be undone anywhere in
     the mode, but redone only on the slide it would remove. */
  let take = (~undo, editors, stack) => {
    let here = index(editors);
    ListUtil.find_with_rest(
      e =>
        if (!same_mode(editors, e)) {
          None;
        } else {
          switch (e.model.scope) {
          | Slide(i) => Option.some_if(i == here, e)
          | Layout({ after, _ }) => Option.some_if(undo || after == here, e)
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

  let inverse = (~from, ~next, scope) =>
    switch (scope) {
    | Layout({ change, id, _ }) =>
      let change =
        switch (change) {
        | Added => Deleted
        | Deleted => Added
        | Renamed
        | Replaced => change
        };
      Layout({
        change,
        before: index(from),
        after: index(next),
        id,
      });
    | Slide(_)
    | Hidden(_) => scope
    };

  /* A restored slide may move again before redo. Its pending deletion
     follows the same shifts as its edits. The step just made already
     has the new position. */
  let move = (editors, scope, stack) =>
    switch (scope) {
    | Slide(_)
    | Hidden(_)
    | Layout({ change: Renamed, _ }) => stack
    | Layout({ change, before, after, id }) =>
      let shift = i =>
        switch (change) {
        | Deleted when i > before => i - 1
        | Added when i >= after => i + 1
        | _ => i
        };
      let moved = scope =>
        switch (scope, change) {
        | (Slide(i), Deleted | Replaced) when i == before => Hidden(id)
        | (Hidden(other), Added | Replaced) when Id.equal(id, other) =>
          Slide(after)
        | (Slide(i), _) => Slide(shift(i))
        | (Layout(layout), _) when !Id.equal(layout.id, id) =>
          Layout({
            ...layout,
            after: shift(layout.after),
          })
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

  /* Undo and redo share one budget. A new action can exceed it by
     one. Drop the far end of the deeper stack, preferring recent steps
     in either direction even if they belong to different slides. */
  let cap = (undo, redo) => {
    let past = List.length(undo);
    let future = List.length(redo);
    if (past + future <= capped_undo_stack_size) {
      (undo, redo, []);
    } else if (past >= future) {
      let (kept, lost) = List.split_n(undo, past - 1);
      (kept, redo, lost);
    } else {
      let (kept, lost) = List.split_n(redo, future - 1);
      (undo, kept, lost);
    };
  };

  /* If the step that could bring a slide back goes away, release the
     edits to that slide, even those on the opposite stack. */
  let forget = (lost, undo, redo) => {
    let gone =
      List.filter_map(lost, ~f=(e: Updated.t(entry)) =>
        switch (e.model.scope) {
        | Layout({ id, _ }) => Some(id)
        | Slide(_)
        | Hidden(_) => None
        }
      );
    if (List.is_empty(gone)) {
      (undo, redo);
    } else {
      let gone = Id.Set.of_list(gone);
      let keep =
        List.filter(~f=(e: Updated.t(entry)) =>
          switch (e.model.scope) {
          | Hidden(id) => !Id.Set.mem(gone, id)
          | Slide(_)
          | Layout(_) => true
          }
        );
      (keep(undo), keep(redo));
    };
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
    let recovered = (): ScratchMode.Scratchpad.t => {
      ...slide,
      name: ScratchMode.Persist.restored_name(prefix, live, slide.name),
    };
    switch (scope) {
    | Slide(_) => put(ScratchMode.Model.restore_edit(~live=here, slide))
    | Layout({ change: Renamed, _ }) =>
      put({
        ...here,
        name: slide.name,
      })
    | Layout({ change: Replaced, _ }) =>
      put(String.equal(here.name, slide.name) ? slide : recovered())
    | Layout({ change: Deleted, before, _ }) => {
        current: before,
        scratchpads: ListUtil.insert(recovered(), slides, before),
      }
    | Layout({ change: Added, _ }) =>
      let scratchpads =
        Option.value_exn(ListUtil.remove_nth(current, slides));
      /* The return slide may have moved or itself been deleted. Names
         stay unique, and renaming clears pending layout redos. */
      let return_to =
        List.findi(scratchpads, ~f=(_, s) =>
          String.equal(s.name, slide.name)
        )
        |> Option.value_map(~default=max(0, current - 1), ~f=fst);
      ScratchMode.Persist.hydrate_current(
        ~settings,
        prefix,
        {
          current: return_to,
          scratchpads,
        },
      );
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
      Exercises(
        ExercisesMode.Model.restore_current(
          m,
          ExercisesMode.Model.get_current(s),
        ),
      )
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

  let snapshot = (~scope, ~focus, state: Model.state): Model.entry => {
    let removed =
      switch (scope) {
      | Layout({ change: Deleted | Replaced, _ }) => true
      | Layout({ change: Added | Renamed, _ })
      | Slide(_)
      | Hidden(_) => false
      };
    let editors = Editors.Model.snapshot(~removed, state.editors);
    {
      scope,
      focus,
      state:
        slim({
          ...state,
          editors,
        }),
    };
  };

  let navigate = (~schedule_action, ~focus, ~undo, model: Model.t) => {
    let (source, destination) =
      undo
        ? (model.undo_stack, model.redo_stack)
        : (model.redo_stack, model.undo_stack);
    let from = model.current;
    switch (take(~undo, from.editors, source)) {
    | None =>
      JsUtil.show_history_toast(undo ? "Nothing to undo" : "Nothing to redo");
      return_quiet(model);
    | Some(({ model: entry, _ } as x, rest)) =>
      JsUtil.hide_history_toast();
      Haz3lcore.FocusEffect.restore(entry.focus);
      /* A rename leaves the live editor and its pending work in place. */
      switch (entry.scope) {
      | Layout({ change: Renamed, _ }) => ()
      | _ => WorkerClient.cancel()
      };
      SampleAnchor.restore_focus();
      let editors = restore_editors(from, entry);
      let current =
        Page.Update.restore(
          ~schedule_action,
          ~from,
          {
            ...entry.state,
            editors,
          },
        );
      let scope = inverse(~from=from.editors, ~next=editors, entry.scope);
      let destination = advance(~undo=!undo, destination);
      let left = snapshot(~scope, ~focus, from);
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
      if (current.historic) {
        JsUtil.hide_history_toast();
      };
      let editors = model.current.editors;
      let next = current.model.editors;
      /* A conversation can be the only work on a new slide. Quiet
         background actions, including rejected replies, do not count. */
      let used =
        switch (action) {
        | Editors(Scratch(AgentAction(_))) => current.is_edit
        | _ => false
        };
      let (undo, redo) =
        if (current.historic
            || used
            || !phys_equal(editors, next)
            && !
                 String.equal(
                   Editors.Model.editor_key(editors),
                   Editors.Model.editor_key(next),
                 )) {
          (
            advance(~undo=true, model.undo_stack),
            advance(~undo=false, model.redo_stack),
          );
        } else {
          (model.undo_stack, model.redo_stack);
        };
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
      | Globals(FinishImportAll(Some(_))) when current.is_edit =>
        update([], [])
      | _ when !current.historic => update(undo, redo)
      | Editors(Scratch(FinishImportScratchpad(Some(_)))) =>
        let keep =
          List.filter(~f=e =>
            !same_mode(editors, e)
            || !Poly.equal(e.model.scope, Slide(index(editors)))
          );
        update(keep(undo), keep(redo));
      | _ =>
        let scope = scope(action, editors, next);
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
        let (branched, redo) = List.partition_tf(redo, ~f=branches);
        let left = snapshot(~scope, ~focus, model.current);
        let undo =
          push_entry(
            {
              ...current,
              model: left,
            },
            undo,
          );
        let (undo, redo, dropped) = cap(undo, redo);
        let (undo, redo) = forget(dropped @ branched, undo, redo);
        /* The new step is a layout marker or an edit at its own index. */
        update(move(editors, scope, undo), move(editors, scope, redo));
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
