open Haz3lcore;
open Util;

/* The exercises mode interface for a theorem exercise. Composed of multiple editors and results. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type cells = {
    prelude: CellEditor.Model.t,
    lemmas: CellEditor.Model.t,
    theorem: CellEditor.Model.t,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type editing_flags = {
    editing_title: bool,
    editing_module_name: bool,
    editing_prompt: bool,
  };

  let editing_flags_false = {
    editing_title: false,
    editing_module_name: false,
    editing_prompt: false,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    title: string,
    module_name: string,
    prompt: string,
    spec: TheoremExercise.spec,
    cells,
    editing_flags,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    [@sexp.option]
    title: option(string),
    [@sexp.option]
    module_name: option(string),
    [@sexp.option]
    prompt: option(string),
    [@sexp.option]
    prelude: option(PersistentZipper.t),
    [@sexp.option]
    statement: option(PersistentZipper.t),
    [@sexp.option]
    lemmas: option(PersistentZipper.t),
    lemmas_result: EvalResult.Model.persistent,
    theorem: EvalResult.Model.persistent,
  };

  let spec_of_t = (model: t): TheoremExercise.spec => {
    {
      ...model.spec,
      title: model.title,
      module_name: model.module_name,
      prompt: model.prompt,
      prelude: model.cells.prelude.editor.editor.state.zipper,
      lemmas: model.cells.lemmas.editor.editor.state.zipper,
      theorem: model.cells.theorem.editor.editor.state.zipper,
    };
  };

  /* A theorem tile contains the name and goal, but not its continuation.
     A paste or a fresh parse can change its ID without changing either.
     Count only identical declarations so a correction to an earlier,
     unrelated theorem cannot displace this proof. */
  let proof_keys = (cell, zipper) => {
    let { term_data, _ }: MakeTerm.t =
      MakeTerm.from_zip_for_sem(zipper, ~root=Exp);
    Zipper.unselect_and_zip(~erase_buffer=true, zipper)
    |> Segment.IDs.all
    |> List.filter_map(~f=id =>
         TermData.root_tile(id, term_data)
         |> Option.filter(~f=tile => Tile.has_label_of(tile, Theorem))
       )
    |> List.fold_map(
         ~init=String.Map.empty,
         ~f=(counts, tile: Tile.t) => {
           /* Display projectors such as Fold do not change the goal. */
           let text =
             MarkerParse.seg_to_text(
               ~projector_to_segment=
                 (p: Base.projector) => Piece.unparenthesize(p.syntax),
               [Tile(tile)],
             );
           let index = Option.value(Map.find(counts, text), ~default=0);
           let key = cell ++ Int.to_string(index) ++ ":" ++ text;
           (
             Map.set(counts, ~key=text, ~data=index + 1),
             (tile.id, Id.mk_str(key)),
           );
         },
       )
    |> snd;
  };

  /* Theorems looks up steps by live ID. Only the saved map uses stable keys. */
  let rekey = (~saving, keys, result: EvalResult.Model.persistent) => {
    let thm_map = result.theorems.thm_map;
    if (Id.Map.is_empty(thm_map)) {
      result;
    } else {
      let thm_map =
        List.fold(
          Lazy.force(keys),
          ~init=thm_map,
          ~f=(map, (live, saved)) => {
            let (from, dest) = saving ? (live, saved) : (saved, live);
            switch (Id.Map.find(map, from)) {
            | None => map
            | Some(data) =>
              Id.Map.set(Id.Map.remove(map, from), ~key=dest, ~data)
            };
          },
        );
      {
        ...result,
        theorems: {
          thm_map: thm_map,
        },
      };
    };
  };

  let keys = (s: TheoremExercise.spec) =>
    lazy(
      proof_keys("prelude", s.prelude)
      @ proof_keys("lemmas", s.lemmas)
      @ proof_keys("statement", s.theorem)
    );

  let persist = (model: t): persistent => {
    let spec = model.spec;
    let current = spec_of_t(model);
    let ids = keys(current);
    let save = result =>
      EvalResult.Model.persist(result) |> rekey(~saving=true, ids);
    let changed = PersistentZipper.if_changed(~equal=String.equal);
    {
      title: changed(~original=spec.title, current.title),
      module_name: changed(~original=spec.module_name, current.module_name),
      prompt: changed(~original=spec.prompt, current.prompt),
      prelude:
        PersistentZipper.persist_changed(
          ~original=spec.prelude,
          current.prelude,
        ),
      statement:
        PersistentZipper.persist_changed(
          ~original=spec.theorem,
          current.theorem,
        ),
      lemmas:
        PersistentZipper.persist_changed(
          ~text_only=true,
          ~original=spec.lemmas,
          current.lemmas,
        ),
      lemmas_result: save(model.cells.lemmas.result),
      theorem: save(model.cells.theorem.result),
    };
  };

  /* The student can edit the lemmas and prove the assigned statement. */
  let students_part = (saved: persistent): persistent => {
    title: None,
    module_name: None,
    prompt: None,
    prelude: None,
    statement: None,
    lemmas: saved.lemmas,
    lemmas_result: saved.lemmas_result,
    theorem: saved.theorem,
  };

  let of_spec = (spec: TheoremExercise.spec): t => {
    {
      spec,
      title: spec.title,
      module_name: spec.module_name,
      prompt: spec.prompt,
      cells: {
        prelude:
          CellEditor.Model.mk(Editor.Model.mk(spec.prelude, ~root=Exp)),
        lemmas: CellEditor.Model.mk(Editor.Model.mk(spec.lemmas, ~root=Exp)),
        theorem:
          CellEditor.Model.mk(Editor.Model.mk(spec.theorem, ~root=Exp)),
      },
      editing_flags: editing_flags_false,
    };
  };

  let unpersist = (spec: TheoremExercise.spec, persistent: persistent): t => {
    let restore = (saved, default) =>
      Option.value_map(
        saved,
        ~default,
        ~f=PersistentZipper.unpersist(~root=Exp),
      );
    let model =
      of_spec({
        ...spec,
        title: Option.value(persistent.title, ~default=spec.title),
        module_name:
          Option.value(persistent.module_name, ~default=spec.module_name),
        prompt: Option.value(persistent.prompt, ~default=spec.prompt),
        prelude: restore(persistent.prelude, spec.prelude),
        lemmas: restore(persistent.lemmas, spec.lemmas),
        theorem: restore(persistent.statement, spec.theorem),
      });
    let ids = keys(model.spec);
    let result = saved =>
      rekey(~saving=false, ids, saved) |> EvalResult.Model.unpersist;
    {
      ...model,
      /* Compare the next save with the assignment, even after a reload. */
      spec,
      cells: {
        ...model.cells,
        lemmas: {
          ...model.cells.lemmas,
          result: result(persistent.lemmas_result),
        },
        theorem: {
          ...model.cells.theorem,
          result: result(persistent.theorem),
        },
      },
    };
  };

  let export_module = (model: t): string => {
    let prefix = "let exercise : Exercise.t = Theorem\n";
    let spec = spec_of_t(model);
    prefix ++ TheoremExercise.show_spec(spec) ++ "\n";
  };

  /* Editors whose problems should appear in the Problems sidebar. All three
     cells are always rendered (Prelude read-only, Theorem prove-only) and
     all are jumpable, so all are listed. */
  let get_problem_editors =
      (model: t): list((option(string), list(CodeEditable.Model.t))) => [
    (Some("Prelude"), [model.cells.prelude.editor]),
    (Some("Lemmas"), [model.cells.lemmas.editor]),
    (Some("Theorem"), [model.cells.theorem.editor]),
  ];

  /* That the lemmas change what the goal means */
  let redefinitions = (model: t): option(list(Redefinitions.part)) => {
    let { term: scratch, info_map, _ }: CachedStatics.t =
      model.cells.lemmas.editor.statics;
    Redefinitions.message(
      ~prelude=model.cells.prelude.editor.statics.term,
      ~scratch,
      info_map,
    );
  };
};

let stitch = (~prelude, ~lemmas, ~theorem) => {
  let append = EditorUtil.append_exp(~modules=true);
  let scratch = append(prelude, lemmas);
  (scratch, append(scratch, theorem));
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type instructor =
    | EditingTitle
    | EditingModuleName
    | EditingPrompt
    | UpdateTitle(string)
    | UpdateModuleName(string)
    | UpdatePrompt(string);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Instructor(instructor)
    | Prelude(CellEditor.Update.t)
    | Lemmas(CellEditor.Update.t)
    | Theorem(CellEditor.Update.t)
    | RefreshStatics;

  let instructor_update =
      (action: instructor, model: Model.t): Updated.t(Model.t) => {
    switch (action) {
    | EditingTitle =>
      Updated.return_quiet({
        ...model,
        editing_flags: {
          ...model.editing_flags,
          editing_title: !model.editing_flags.editing_title,
        },
      })
    | EditingModuleName =>
      Updated.return_quiet({
        ...model,
        editing_flags: {
          ...model.editing_flags,
          editing_module_name: !model.editing_flags.editing_module_name,
        },
      })
    | EditingPrompt =>
      Updated.return_quiet({
        ...model,
        editing_flags: {
          ...model.editing_flags,
          editing_prompt: !model.editing_flags.editing_prompt,
        },
      })
    | UpdateTitle(title) =>
      Updated.return({
        ...model,
        title,
      })
      |> Updated.step_if_changed(String.equal, model.title, title)
    | UpdateModuleName(module_name) =>
      Updated.return({
        ...model,
        module_name,
      })
      |> Updated.step_if_changed(String.equal, model.module_name, module_name)
    | UpdatePrompt(prompt) =>
      Updated.return({
        ...model,
        prompt,
      })
      |> Updated.step_if_changed(String.equal, model.prompt, prompt)
    };
  };

  let instructor_update =
      (~settings: Settings.t, action: instructor, model: Model.t)
      : Updated.t(Model.t) =>
    if (settings.instructor_mode) {
      instructor_update(action, model);
    } else {
      Updated.return_quiet(model);
    };

  let prelude_mode = (~instructor_mode): CellEditor.Update.mode =>
    instructor_mode ? Editable : ReadOnly;
  let theorem_mode = (~instructor_mode): CellEditor.Update.mode =>
    instructor_mode ? Editable : ProveOnly;

  let without_rejected_steps = (~instructor_mode, model: Model.t): Model.t => {
    let for_mode = (mode, cell: CellEditor.Model.t) =>
      CellEditor.Model.with_editor(
        CellEditor.Update.without_rejected_steps(mode, cell.editor.editor),
        cell,
      );
    {
      ...model,
      cells: {
        ...model.cells,
        prelude:
          for_mode(prelude_mode(~instructor_mode), model.cells.prelude),
        theorem:
          for_mode(theorem_mode(~instructor_mode), model.cells.theorem),
      },
    };
  };

  let update = (~settings: Settings.t, action: t, model: Model.t) => {
    switch (action) {
    | Instructor(action) => instructor_update(~settings, action, model)
    | Prelude(action) =>
      let* new_cell =
        CellEditor.Update.update(
          ~settings,
          ~mode=prelude_mode(~instructor_mode=settings.instructor_mode),
          action,
          model.cells.prelude,
        );
      {
        ...model,
        cells: {
          ...model.cells,
          prelude: new_cell,
        },
      };
    | Lemmas(action) =>
      let* new_cell =
        CellEditor.Update.update(
          ~settings,
          ~mode=Editable,
          action,
          model.cells.lemmas,
        );
      {
        ...model,
        cells: {
          ...model.cells,
          lemmas: new_cell,
        },
      };
    | Theorem(action) =>
      let* new_cell =
        CellEditor.Update.update(
          ~settings,
          ~mode=theorem_mode(~instructor_mode=settings.instructor_mode),
          action,
          model.cells.theorem,
        );
      {
        ...model,
        cells: {
          ...model.cells,
          theorem: new_cell,
        },
      };
    | RefreshStatics =>
      CodeWithStatics.StaticsDebounce.force_on_next := true;
      model |> Updated.return_quiet(~recalculate=true);
    };
  };

  let calculate =
      (
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~schedule_action,
        model: Model.t,
      )
      : Model.t => {
    let statics_mode =
      CodeWithStatics.StaticsDebounce.consume(~is_edited, ~schedule_refresh=() =>
        schedule_action(RefreshStatics)
      );

    // Work out the terms
    let just_prelude_term =
      MakeTerm.from_zip_for_sem(
        model.cells.prelude.editor.editor.state.zipper,
        ~root=Exp,
      ).
        term;
    let just_lemmas_term =
      MakeTerm.from_zip_for_sem(
        model.cells.lemmas.editor.editor.state.zipper,
        ~root=Exp,
      ).
        term;
    let just_theorem_term =
      MakeTerm.from_zip_for_sem(
        model.cells.theorem.editor.editor.state.zipper,
        ~root=Exp,
      ).
        term;

    let (stitched_scratch, stitched_theorem) =
      stitch(
        ~prelude=just_prelude_term,
        ~lemmas=just_lemmas_term,
        ~theorem=just_theorem_term,
      );

    // Worker Setup
    let requests = EvalRequest.mk();

    // Calculate each cell
    let prelude =
      model.cells.prelude
      |> CellEditor.Update.calculate(
           ~settings,
           ~autoprobe_mode,
           ~is_edited,
           ~statics_mode,
           ~queue_worker=Some(EvalRequest.queue(requests, "prelude")),
           ~stitch=_ =>
           just_prelude_term
         );
    let lemmas =
      model.cells.lemmas
      |> CellEditor.Update.calculate(
           ~settings,
           ~autoprobe_mode,
           ~is_edited,
           ~statics_mode,
           ~queue_worker=Some(EvalRequest.queue(requests, "lemmas")),
           ~stitch=_ =>
           stitched_scratch
         );
    let model = {
      ...model,
      cells: {
        ...model.cells,
        prelude,
        lemmas,
      },
    };
    let theorem =
      switch (Model.redefinitions(model)) {
      | None =>
        model.cells.theorem
        |> CellEditor.Update.calculate(
             ~settings,
             ~autoprobe_mode,
             ~is_edited,
             ~statics_mode,
             ~queue_worker=Some(EvalRequest.queue(requests, "theorem")),
             ~stitch=_ =>
             stitched_theorem
           )
      /* The steps of a proof are looked for again in the goal, and one that is
         not found is dropped. While the lemmas change what the goal means, the
         proof stays that of the last lemmas that did not, and only the editor
         follows the caret. */
      | Some(_) =>
        let { editor, result }: CellEditor.Model.t = model.cells.theorem;
        {
          editor:
            CodeEditable.Update.calculate(
              ~settings,
              ~autoprobe_mode,
              ~is_edited,
              ~statics_mode=Defer,
              ~stitch=_ => stitched_theorem,
              ~dynamics=EvalResult.Model.dynamics(result),
              ~run=Unsettled,
              ~is_dynamic_term=false,
              editor,
            ),
          /* No result calculation here to revoke a reply for the old goal.
             When the goal returns a pending run will ask again. */
          result: {
            ...result,
            asked: None,
            pending_eval_ids: Id.Map.empty,
          },
        };
      };

    // Send to worker

    /* Keep the request number and the reply route together. Capture
       just that number in the callbacks, leaving the cells free. */
    let routes = [
      ("prelude", (prelude.result.asked, a => Prelude(a))),
      ("lemmas", (lemmas.result.asked, a => Lemmas(a))),
      ("theorem", (theorem.result.asked, a => Theorem(a))),
    ];
    let pos_of_key = key =>
      List.Assoc.find(routes, key, ~equal=String.equal)
      |> Option.value(~default=(None, _ => failwith("invalid key")));
    EvalRequest.send(
      requests, ~pos_of_key, ~asked=fst, ~dispatch=((_, wrap), action) =>
      schedule_action(wrap(ResultAction(action)))
    );

    {
      ...model,
      cells: {
        ...model.cells,
        theorem,
      },
    };
  };
};

module Selection = {
  open Cursor;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | TextBox
    | Prelude(CellEditor.Selection.t)
    | Lemmas(CellEditor.Selection.t)
    | Theorem(CellEditor.Selection.t);

  let get_cursor_info =
      (
        ~settings: Settings.t,
        ~inject: Update.t => Ui_effect.t(unit),
        ~selection: t,
        model: Model.t,
      )
      : cursor(Update.t) => {
    switch (selection) {
    | TextBox => Cursor.empty
    | Prelude(s) =>
      let+ a =
        CellEditor.Selection.get_cursor_info(
          ~inject=a => inject(Prelude(a)),
          ~selection=s,
          ~mode=
            Update.prelude_mode(~instructor_mode=settings.instructor_mode),
          model.cells.prelude,
        );
      Update.Prelude(a);
    | Lemmas(s) =>
      let+ a =
        CellEditor.Selection.get_cursor_info(
          ~inject=a => inject(Lemmas(a)),
          ~selection=s,
          ~mode=Editable,
          model.cells.lemmas,
        );
      Update.Lemmas(a);
    | Theorem(s) =>
      let+ a =
        CellEditor.Selection.get_cursor_info(
          ~inject=a => inject(Theorem(a)),
          ~selection=s,
          ~mode=
            Update.theorem_mode(~instructor_mode=settings.instructor_mode),
          model.cells.theorem,
        );
      Update.Theorem(a);
    };
  };

  let jump_to_tile = (tile, model: Model.t): option((Update.t, t)) => {
    open OptUtil.Syntax;
    let (let.or) = (v: option('b), f: unit => option('b)) => {
      switch (v) {
      | Some(x) => Some(x)
      | None => f()
      };
    };

    let.or () = {
      let* _ =
        TermData.root_piece(
          tile,
          model.cells.prelude.editor.editor.syntax.term_data,
        );
      Some((
        Update.Prelude(MainEditor(Perform(Move(Goal(TileId(tile)))))),
        Prelude(CellEditor.Selection.MainEditor),
      ));
    };
    let.or () = {
      let* _ =
        TermData.root_piece(
          tile,
          model.cells.lemmas.editor.editor.syntax.term_data,
        );
      Some((
        Update.Lemmas(MainEditor(Perform(Move(Goal(TileId(tile)))))),
        Lemmas(CellEditor.Selection.MainEditor),
      ));
    };

    let* _ =
      TermData.root_piece(
        tile,
        model.cells.theorem.editor.editor.syntax.term_data,
      );
    Some((
      Update.Theorem(MainEditor(Perform(Move(Goal(TileId(tile)))))),
      Theorem(CellEditor.Selection.MainEditor),
    ));
  };
};

module View = {
  let view =
      (
        ~globals: Globals.t,
        ~take_focus: Selection.t => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~inject_explainthis: ExplainThisUpdate.update => Ui_effect.t(unit),
        ~selection: option(Selection.t),
        model: Model.t,
      ) => {
    let editing_flags = model.editing_flags;
    let on_focus_textbox = _ => take_focus(TextBox);

    let title_view =
      InstructorEditViews.title_view(
        ~instructor_mode=globals.settings.instructor_mode,
        ~is_editing=editing_flags.editing_title,
        ~title=model.title,
        ~on_focus_textbox,
        ~toggle_editing=_ => inject(Instructor(EditingTitle)),
        ~update_title=t => inject(Instructor(UpdateTitle(t))),
      );

    let module_name_view =
      InstructorEditViews.module_name_view(
        ~instructor_mode=globals.settings.instructor_mode,
        ~is_editing=editing_flags.editing_module_name,
        ~module_name=model.module_name,
        ~on_focus_textbox,
        ~toggle_editing=_ => inject(Instructor(EditingModuleName)),
        ~update_module_name=m => inject(Instructor(UpdateModuleName(m))),
      );

    let prompt_view =
      InstructorEditViews.prompt_view(
        ~globals,
        ~inject_explainthis,
        ~instructor_mode=globals.settings.instructor_mode,
        ~is_editing=editing_flags.editing_prompt,
        ~prompt=model.prompt,
        ~on_focus_textbox,
        ~toggle_editing=_ => inject(Instructor(EditingPrompt)),
        ~update_prompt=p => inject(Instructor(UpdatePrompt(p))),
      );

    let prelude_view =
      CellEditor.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(a) => take_focus(Prelude(a)),
        ~selected=
          switch (selection) {
          | Some(Prelude(s)) => Some(s)
          | _ => None
          },
        ~inject=a => inject(Prelude(a)),
        ~mode=
          Update.prelude_mode(
            ~instructor_mode=globals.settings.instructor_mode,
          ),
        ~result_kind=`NoResults,
        ~caption=CellCommon.caption("Prelude (Read-Only)"),
        ~lines=true,
        model.cells.prelude,
      );

    let redefinitions = Model.redefinitions(model);
    let lemmas_view =
      CellEditor.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(a) => take_focus(Lemmas(a)),
        ~selected=
          switch (selection) {
          | Some(Lemmas(s)) => Some(s)
          | _ => None
          },
        ~inject=a => inject(Lemmas(a)),
        ~mode=Editable,
        ~result_kind=`NoTheorems,
        ~caption=
          Virtual_dom.Vdom.Node.div([
            CellCommon.caption("Lemmas / Scratch Space"),
            ...Option.to_list(redefinitions)
               |> List.map(~f=message =>
                    WebUtil.div_c(
                      "cell-error",
                      List.map(
                        message,
                        ~f=
                          fun
                          | Redefinitions.Text(s) =>
                            Virtual_dom.Vdom.Node.text(s)
                          /* As a name in the label of a step */
                          | Code(s) =>
                            WebUtil.span_c(
                              "substituted-var",
                              [Virtual_dom.Vdom.Node.text(s)],
                            ),
                      ),
                    )
                  ),
          ]),
        ~lines=true,
        model.cells.lemmas,
      );

    let theorem_view =
      CellEditor.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(a) => take_focus(Theorem(a)),
        ~selected=
          switch (selection) {
          | Some(Theorem(s)) => Some(s)
          | _ => None
          },
        ~inject=a => inject(Theorem(a)),
        ~mode=
          Update.theorem_mode(
            ~instructor_mode=globals.settings.instructor_mode,
          ),
        /* The proof is kept, and shown again for the goal as it was. */
        ~result_kind=
          Option.is_some(redefinitions) ? `NoResults : `JustTheorems,
        ~caption=CellCommon.caption("Theorem (Prove-Only)"),
        ~lines=true,
        model.cells.theorem,
      );

    let score_view =
      Grading.score_view(
        Theorems.Model.get_score(model.cells.theorem.result.theorems)
        |> Option.value(~default=(Float.nan, Float.nan))
        |> (
          ((earned, total)) =>
            switch (redefinitions) {
            | None => (earned, total)
            /* There is a theorem to prove, though none is known yet when the
               page was loaded with these lemmas. */
            | Some(_) => (0., Float.(total >= 1.) ? total : 1.)
            }
        ),
      );

    [
      score_view,
      title_view,
      module_name_view,
      prompt_view,
      prelude_view,
      lemmas_view,
      theorem_view,
    ];
  };
};
