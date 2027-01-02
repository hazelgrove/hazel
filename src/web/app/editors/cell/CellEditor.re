open Haz3lcore;
open Virtual_dom.Vdom;
open Node;
open Poly;

/* A "Cell" with user-editable text at the top, and evaluation results at the bottom. */
// This file follows conventions in [docs/ui-architecture.md]

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    editor: CodeEditable.Model.t,
    result: EvalResult.Model.t,
  };

  let mk = editor => {
    editor: CodeEditable.Model.mk(editor),
    result: EvalResult.Model.init,
  };
  /* The cell with [editor] as its main editor, keeping the cell's calculated
     statics, dynamics and context menu. Modes that keep a cell's text
     separately from the cell use this to run an action on their own text
     against the cell's statics. */
  let with_editor = (editor: Editor.t, model: t): t => {
    ...model,
    editor: {
      ...model.editor,
      editor,
    },
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    editor: CodeEditable.Model.persistent,
    result: EvalResult.Model.persistent,
  };

  let persist = (model: t): persistent => {
    editor: model.editor |> CodeEditable.Model.persist,
    result: model.result |> EvalResult.Model.persist,
  };

  let unpersist = (~settings as _=?, { editor, result }: persistent): t => {
    editor: CodeEditable.Model.unpersist(editor),
    result: EvalResult.Model.unpersist(result),
  };

  /* A cell holding a slide's stored source, with an un-run result.
     Slide sources are text-backed zippers (see PersistentZipper). */
  let from_persistent_zipper = (~root, zipper: PersistentZipper.t): persistent => {
    editor: zipper |> Editor.Model.mk_persistent(~root),
    result: EvalResult.Model.init |> EvalResult.Model.persist,
  };

  let to_string = (model: t) => model.editor |> CodeEditable.Model.to_string;
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | MainEditor(CodeEditable.Update.t)
    | ResultAction(EvalResult.Update.t);

  let has_pending_cursor = (editor: CodeEditable.Model.t): bool =>
    Option.is_some(
      editor.editor.state.zipper.refractors.pending_probe_cursor,
    );

  /* What a cell takes from the user. */
  type mode =
    | Editable
    | ReadOnly
    | ProveOnly; /* ReadOnly, except that its theorems can be proved */

  let rec takes_result_action = (mode, action: EvalResult.Update.t): bool =>
    switch (mode) {
    | Editable => true
    | ReadOnly => EvalResult.Update.applies_to_read_only(action)
    | ProveOnly =>
      switch (action) {
      | TheoremsAction(_) => true
      | ToggleStepper
      | StepperAction(_)
      | EvalEditorAction(_)
      | UpdateResult(_)
      | StartStreamingEval
      | MergeStreamingEval(_) =>
        EvalResult.Update.applies_to_read_only(action)
      | Answer(_, action) => takes_result_action(mode, action)
      }
    };

  /* What a cell takes on its main editor: its menu, keys, probes and
     projectors, the palette and the inspector offer nothing else. */
  let takes = (mode, command: ContextMenu.command): bool =>
    switch (mode) {
    | Editable => true
    | ReadOnly
    | ProveOnly => CodeSelectable.Update.takes_command(command)
    };

  /* A cell that is not [Editable] takes only selection actions (see
     CodeSelectable) on its main editor. What a cell does not take is quietly
     ignored. An action on the main editor runs against the cell's calculated
     statics, so statics-driven moves (go to definition, next problem) work. */
  let update_with_check =
      (~check_rename=?, ~settings, ~mode, action, model: Model.t)
      : Updated.t(Model.t) => {
    switch (action) {
    | MainEditor(action) =>
      let* editor =
        switch (mode) {
        | Editable =>
          CodeEditable.Update.update(
            ~check_rename?,
            ~settings,
            action,
            model.editor,
          )
        | ReadOnly
        | ProveOnly =>
          /* Tab has nothing to accept or put down here, which leaves its move
             to the next problem. Mapped here and not in CodeSelectable, whose
             other users (results, steppers) are not cells. */
          let selection_action =
            switch (action) {
            | TAB =>
              Some(CodeSelectable.Update.Move(Goal(NextProblem(Right))))
            | Perform(_)
            | ContextMenu(_)
            | RenameField(_)
            | DebugConsole(_) => CodeSelectable.Update.convert_action(action)
            };
          switch (selection_action) {
          | Some(action) =>
            CodeSelectable.Update.update(~settings, action, model.editor)
          | None => Updated.return_quiet(model.editor)
          };
        };
      {
        ...model,
        editor,
      };
    | ResultAction(action) when !takes_result_action(mode, action) =>
      Updated.return_quiet(model)
    | ResultAction(action) =>
      let updated =
        EvalResult.Update.update(
          ~settings={
            ...settings,
            core: {
              ...settings.core,
              assist: false,
            },
          },
          action,
          model.result,
        );
      /* If the editor has pending_probe_cursor, force recalculation so
         resolve_pending_probe_cursor can run with the new dynamics */
      let needs_recalc = has_pending_cursor(model.editor);
      {
        ...updated,
        recalculate: updated.recalculate || needs_recalc,
        model: {
          ...model,
          result: updated.model,
        },
      };
    };
  };

  let update = (~settings, ~mode, action, cell) =>
    update_with_check(~settings, ~mode, action, cell);
  /* Each mode supplies its usual stitching and the way to put a cell
     back. The command asks here only after it has a candidate zipper.
     Keep the checked programs private until every check has passed. */
  exception Refused(string);
  let update_stitched =
      (
        ~settings: Settings.t,
        ~mode,
        ~put,
        ~map_programs,
        action,
        cell: Model.t,
        model,
      ) => {
    let approved: ref(option((_, CachedStatics.t))) =
      ref(None: option(_));
    let check_rename =
        (target: Rename.target, name, zipper, initial: CachedStatics.t) => {
      let editor = cell.editor.editor;
      let proposed =
        Model.with_editor(
          {
            ...editor,
            state: {
              ...editor.state,
              zipper,
            },
          },
          cell,
        );
      let current: ref(option(CachedStatics.t)) = ref(None: option(_));
      let other_refusal: ref(option(string)) = ref(None: option(_));
      let memo = ref([]);
      let check = (c: Model.t, term) => {
        let local = Int.equal(c.editor.view_id, cell.editor.view_id);
        if (!local && Option.is_some(other_refusal^)) {
          c;
        } else {
          let source = c.editor.editor;
          let z = source.state.zipper;
          /* The same program can have two views. Only the completion comes
             from the individual zipper. A different probe set changes the
             statics request and needs its own result. */
          let probes = CachedStatics.probe_ids_of_zipper(z);
          let updated =
            switch (
              List.find(memo^, ~f=(s: CachedStatics.t) =>
                phys_equal(term, s.term)
                && Util.Id.Map.equal(Unit.equal, probes, s.probe_ids)
              )
            ) {
            | Some(s) =>
              let (_, completion) =
                MakeTerm.from_zip_for_sem_with_completion(
                  z,
                  ~root=source.root,
                );
              {
                ...s,
                completion: Some(completion),
              };
            | None =>
              let before =
                local
                  ? initial : CachedStatics.up_to_date(z, c.editor.statics);
              if (before.outdated || Util.Id.Map.is_empty(before.info_map)) {
                let reason = "Wait for the exercise to finish checking.";
                if (local) {
                  raise(Refused(reason));
                } else {
                  other_refusal := Some(reason);
                  before;
                };
              } else if (!Util.Id.Map.mem(before.info_map, target.site)) {
                before;
              } else {
                let checked =
                  CachedStatics.init(
                    ~settings=settings.core,
                    ~is_dynamic_term=false,
                    ~root=source.root,
                    ~stitch=_ => term,
                    z,
                  );
                switch (
                  Rename.verify(
                    ~before=before.info_map,
                    ~after=checked.info_map,
                    ~uses_before=?local ? Some(target.ids) : None,
                    ~site=target.site,
                    ~old_name=target.name,
                    name,
                  )
                ) {
                | Ok () =>
                  memo := [checked, ...memo^];
                  checked;
                | Error(reason) =>
                  if (local) {
                    raise(Refused(reason));
                  } else {
                    /* A refusal must not reveal a name from a hidden test.
                       Record it rather than raising immediately so the edited
                       cell's own reason still wins when another cell runs first. */
                    other_refusal :=
                      Some("This change would affect another cell.");
                    before;
                  }
                };
              };
            };
          if (local) {
            current := Some(updated);
          };
          {
            ...c,
            editor: {
              ...c.editor,
              statics: updated,
              checked_edit: true,
            },
          };
        };
      };
      switch (map_programs(put(model, proposed), check)) {
      | exception (Refused(reason)) => Error(reason)
      | verified =>
        switch (other_refusal^) {
        | Some(reason) => Error(reason)
        | None =>
          approved := Some((verified, Option.value_exn(current^)));
          Ok();
        }
      };
    };
    let* changed =
      update_with_check(~check_rename, ~settings, ~mode, action, cell);
    switch (approved^) {
    | None => put(model, changed)
    | Some((verified, statics)) =>
      put(
        verified,
        {
          ...changed,
          editor: {
            ...changed.editor,
            statics,
            checked_edit: true,
          },
        },
      )
    };
  };

  let run = ({ editor, result }: Model.t): Language.Dynamics.run =>
    editor.statics.outdated ? Unsettled : EvalResult.Model.run(result);

  let calculate =
      (
        ~settings,
        ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
        ~is_edited,
        ~statics_mode=StaticsMode.Normal,
        ~queue_worker,
        ~stitch,
        ~ana=?,
        { editor, result }: Model.t,
      )
      : Model.t => {
    /* First pass: calculate editor with current dynamics. These may be from
       before an edit, or lack a probe that this very pass adds, and only the
       result's calculation below can tell: this pass settles nothing. */
    let was_outdated = editor.statics.outdated;
    let editor =
      CodeEditable.Update.calculate(
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~statics_mode,
        ~stitch,
        ~ana?,
        ~dynamics=EvalResult.Model.dynamics(result),
        ~run=Unsettled,
        ~is_dynamic_term=false,
        editor,
      );
    /* Save probe results reference before result calculation */
    let probes_before = EvalResult.Model.probe_results(result);
    /* A failed result brings no new dynamics to ask for a second pass. */
    let result_arrived = Util.Calc.is_new(result.result);
    /* Calculate result (may produce new dynamics from worker) */
    let result =
      EvalResult.Update.calculate(
        ~settings={
          ...settings,
          assist: false,
        },
        ~queue_worker,
        ~is_edited,
        ~pinned=editor.editor.state.zipper.refractors.sample_focus.pinned,
        editor |> CodeEditable.Model.get_statics,
        result,
      );
    /* Detect if dynamics changed (ensures cursor aligns with render-time dynamics).
     * Compare inner maps, not Option wrappers (Option.map creates new Some each call) */
    let probes_after = EvalResult.Model.probe_results(result);
    let dynamics_changed =
      switch (probes_before, probes_after) {
      | (None, None) => false
      | (Some(a), Some(b)) => !phys_equal(a, b)
      | _ => true
      };
    let run =
      run({
        editor,
        result,
      });
    /* While statics are left behind by an edit no run counts, and catching up
       may start none: the last one is then of this program after all. */
    let statics_caught_up = was_outdated && !editor.statics.outdated;
    /* Second pass: if there is something that this run settles, dynamics changed
       since the first pass, a result has just arrived, or it counts only now */
    let needs_second_pass =
      ProbeFocus.is_due(
        ~run,
        ~autoprobe_mode,
        ~dynamics=EvalResult.Model.dynamics(result),
        ~syntax=editor.editor.syntax,
        ~info_map=editor.statics.info_map,
        editor.editor.state.zipper,
      )
      || dynamics_changed
      || result_arrived
      || statics_caught_up;
    let editor =
      if (needs_second_pass) {
        /* Pass autoprobe_mode to second pass to avoid clear_autoprobe removing the probe */
        CodeEditable.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~is_edited=false, /* Not an edit, just resolving a pending cursor */
          ~stitch,
          ~ana?,
          ~dynamics=EvalResult.Model.dynamics(result),
          ~run,
          ~is_dynamic_term=false,
          editor,
        );
      } else {
        editor;
      };
    {
      editor,
      result,
    };
  };
};

module Selection = {
  open Cursor;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | MainEditor
    | Result(EvalResult.Selection.t);

  let get_cursor_info =
      (
        ~inject: Update.t => Ui_effect.t(unit),
        ~selection,
        /* the one [Update.update] is given for this cell */
        ~mode: Update.mode,
        model: Model.t,
      )
      : cursor(Update.t) => {
    switch (selection) {
    | MainEditor =>
      let+ ci =
        CodeEditable.Selection.get_cursor_info(
          ~inject=a => inject(MainEditor(a)),
          ~selection=(),
          ~takes=Update.takes(mode),
          model.editor,
        );
      Update.MainEditor(ci);
    | Result(selection) =>
      let+ ci =
        EvalResult.Selection.get_cursor_info(
          ~inject=a => inject(ResultAction(a)),
          ~selection,
          model.result,
        );
      Update.ResultAction(ci);
    };
  };

  let jump_to_tile = (tile, model: Model.t): option((Update.t, t)) => {
    CodeEditable.Selection.jump_to_tile(tile, model.editor)
    |> Option.map(~f=x => (Update.MainEditor(x), MainEditor));
  };
};

module View = {
  type event =
    | MakeActive(Selection.t);

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected: option(Selection.t),
        ~caption: option(Node.t)=?,
        /* the one [Update.update] is given for this cell */
        ~mode: Update.mode,
        ~result_kind=?,
        ~locked=false,
        /* show line numbers (when the setting is on); opt out for
           embedded snippets that are not a cell of their own */
        ~lines=true,
        /* opt out for cells that are not the viewport-culling scope */
        ~cull=true,
        /* opt out for cells that are as wide as their code, which then has
           nowhere to scroll */
        ~scroll_code=true,
        model: Model.t,
      ) => {
    let (footer, overlays) =
      EvalResult.View.view(
        ~globals={
          ...globals,
          settings: {
            ...globals.settings,
            core: {
              ...globals.settings.core,
              assist: false,
            },
          },
        },
        ~signal=
          fun
          | MakeActive(a) => signal(MakeActive(Result(a)))
          | JumpTo(id) =>
            Effect.Many([
              signal(MakeActive(MainEditor)),
              inject(MainEditor(Perform(Move(Goal(TileId(id)))))),
            ]),
        ~inject=a => inject(ResultAction(a)),
        ~selected={
          switch (selected) {
          | Some(Result(a)) => Some(a)
          | _ => None
          };
        },
        ~result_kind?,
        ~locked,
        model.result,
      );
    let editor =
      CodeEditable.View.view(
        ~globals,
        ~shown=false,
        ~signal=
          locked
            ? _ => Ui_effect.Ignore
            : fun
              | MakeActive => signal(MakeActive(MainEditor)),
        ~edit_mode=
          locked
            ? EditMode.ReadOnly
            : Editable({
                inject: action => inject(MainEditor(action)),
                escape: _ => Ui_effect.Ignore,
                take_focus: _ => Ui_effect.Ignore,
                focus: selected == Some(MainEditor) ? Some() : None,
              }),
        ~takes=Update.takes(mode),
        ~overlays=overlays(model.editor.editor),
        ~lines,
        ~cull,
        ~dynamics=EvalResult.Model.dynamics(model.result),
        ~incr_eval=EvalResult.Model.latest_incr_eval(model.result),
        ~pending_eval_ids=EvalResult.Model.pending_eval_ids(model.result),
        ~show_active_eval=EvalResult.Model.eval_is_pending(model.result),
        model.editor,
      );
    div(
      ~attrs=[Attr.classes(["cell", locked ? "locked" : "unlocked"])],
      Option.to_list(caption)
      @ [
        /* The code scrolls sideways in this box (cell.css), so a long line
         * widens neither the cell nor the result views in the footer. */
        scroll_code
          ? div(
              ~attrs=[Attr.class_(Util.JsUtil.CodeScroll.class_name)],
              [editor],
            )
          : editor,
      ]
      @ footer,
    );
  };
};
