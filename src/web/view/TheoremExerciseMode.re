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
    id: Id.t,
    title: string,
    module_name: string,
    prompt: string,
    max_points: int,
    cells,
    editing_flags,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    lemmas: CellEditor.Model.persistent,
    theorem: EvalResult.Model.persistent,
  };

  let persist = (model: t): persistent => {
    lemmas: model.cells.lemmas |> CellEditor.Model.persist,
    theorem: model.cells.theorem.result |> EvalResult.Model.persist,
  };

  let unpersist =
      (~settings, spec: TheoremExercise.spec, persistent: persistent): t => {
    {
      id: spec.id,
      title: spec.title,
      module_name: spec.module_name,
      prompt: spec.prompt,
      max_points: spec.max_points,
      cells: {
        prelude:
          CellEditor.Model.mk(Editor.Model.mk(spec.prelude, ~root=Exp)),
        lemmas: persistent.lemmas |> CellEditor.Model.unpersist(~settings),
        theorem: {
          editor:
            CellEditor.Model.mk(Editor.Model.mk(spec.theorem, ~root=Exp)).
              editor,
          result: persistent.theorem |> EvalResult.Model.unpersist,
        },
      },
      editing_flags: editing_flags_false,
    };
  };

  let of_spec = (spec: TheoremExercise.spec): t => {
    {
      id: spec.id,
      title: spec.title,
      module_name: spec.module_name,
      prompt: spec.prompt,
      max_points: spec.max_points,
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

  let spec_of_t = (model: t): TheoremExercise.spec => {
    {
      id: model.id,
      title: model.title,
      module_name: model.module_name,
      prompt: model.prompt,
      max_points: model.max_points,
      prelude: model.cells.prelude.editor.editor.state.zipper,
      lemmas: model.cells.lemmas.editor.editor.state.zipper,
      theorem: model.cells.theorem.editor.editor.state.zipper,
    };
  };

  let export_module = (model: t): string => {
    let prefix = "let exercise : Exercise.t = Theorem\n";
    let spec = spec_of_t(model);
    prefix ++ TheoremExercise.show_spec(spec) ++ "\n";
  };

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

  let map_editors =
      (~cell: CellEditor.Model.t => CellEditor.Model.t, model: t): t => {
    id: model.id,
    title: model.title,
    module_name: model.module_name,
    prompt: model.prompt,
    max_points: model.max_points,
    cells: {
      prelude: cell(model.cells.prelude),
      lemmas: cell(model.cells.lemmas),
      theorem: cell(model.cells.theorem),
    },
    editing_flags: model.editing_flags,
  };

  /* Editors whose problems should appear in the Problems sidebar. All three
     cells are always rendered (Prelude read-only, Theorem prove-only) and
     all are jumpable, so all are listed. */
  let get_problem_editors =
      (model: t): list((option(string), list(CellEditor.Model.t))) => {
    /* The worker sends the Lemmas result to Prelude too. Only Lemmas
       tracks its freshness. A frozen proof likewise keeps an old result.
       Problems already shares current reports across all three editors. */
    let without_result = (cell: CellEditor.Model.t) => {
      ...cell,
      result: EvalResult.Model.init,
    };
    let theorem = model.cells.theorem;
    [
      (Some("Prelude"), [without_result(model.cells.prelude)]),
      (Some("Lemmas"), [model.cells.lemmas]),
      (
        Some("Theorem"),
        [
          Option.is_some(redefinitions(model))
            ? without_result(theorem) : theorem,
        ],
      ),
    ];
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
    | UpdateModuleName(module_name) =>
      Updated.return({
        ...model,
        module_name,
      })
    | UpdatePrompt(prompt) =>
      Updated.return({
        ...model,
        prompt,
      })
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

  let update = (~settings: Settings.t, action: t, model: Model.t) => {
    switch (action) {
    | Instructor(action) => instructor_update(~settings, action, model)
    | Prelude(action) when settings.instructor_mode =>
      let* new_cell =
        CellEditor.Update.update(~settings, action, model.cells.prelude);
      {
        ...model,
        cells: {
          ...model.cells,
          prelude: new_cell,
        },
      };
    | Prelude(MainEditor(action))
        when Option.is_some(CodeSelectable.Update.convert_action(action)) =>
      let* new_cell =
        CellEditor.Update.update(
          ~settings,
          MainEditor(action),
          model.cells.prelude,
        );
      {
        ...model,
        cells: {
          ...model.cells,
          prelude: new_cell,
        },
      };
    /* Its result and samples come from the worker for a student too. */
    | Prelude(ResultAction(result_action) as action)
        when EvalResult.Update.applies_to_read_only(result_action) =>
      let* new_cell =
        CellEditor.Update.update(~settings, action, model.cells.prelude);
      {
        ...model,
        cells: {
          ...model.cells,
          prelude: new_cell,
        },
      };
    | Prelude(_) =>
      print_endline("Instructor-only action");
      Updated.return_quiet(model);
    | Lemmas(action) =>
      let* new_cell =
        CellEditor.Update.update(~settings, action, model.cells.lemmas);
      {
        ...model,
        cells: {
          ...model.cells,
          lemmas: new_cell,
        },
      };
    | Theorem(action) when settings.instructor_mode =>
      let* new_cell =
        CellEditor.Update.update(~settings, action, model.cells.theorem);
      {
        ...model,
        cells: {
          ...model.cells,
          theorem: new_cell,
        },
      };
    | Theorem(MainEditor(action))
        when Option.is_some(CodeSelectable.Update.convert_action(action)) =>
      let* new_cell =
        CellEditor.Update.update(
          ~settings,
          MainEditor(action),
          model.cells.theorem,
        );
      {
        ...model,
        cells: {
          ...model.cells,
          theorem: new_cell,
        },
      };
    | Theorem(ResultAction(action)) =>
      let* new_cell =
        CellEditor.Update.update(
          ~settings,
          ResultAction(action),
          model.cells.theorem,
        );
      {
        ...model,
        cells: {
          ...model.cells,
          theorem: new_cell,
        },
      };
    | Theorem(MainEditor(_)) =>
      print_endline("Instructor-only action");
      Updated.return_quiet(model);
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
    let worker_request: ref(list((string, WorkerServer.Request.value))) =
      ref([]);
    let queue_worker = (pos, req_value: WorkerServer.Request.value) => {
      worker_request := worker_request^ @ [(pos, req_value)];
    };

    // Calculate each cell
    let prelude =
      model.cells.prelude
      |> CellEditor.Update.calculate(
           ~settings,
           ~autoprobe_mode,
           ~is_edited,
           ~statics_mode,
           ~queue_worker=Some(queue_worker("prelude")),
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
           ~queue_worker=Some(queue_worker("lemmas")),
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
             ~queue_worker=Some(queue_worker("theorem")),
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
              ~is_dynamic_term=false,
              editor,
            ),
          result,
        };
      };

    // Send to worker

    let dispatch = (key, action) =>
      switch (key) {
      | "lemmas" =>
        schedule_action(Prelude(ResultAction(action)));
        schedule_action(Lemmas(ResultAction(action)));
      | "theorem" => schedule_action(Theorem(ResultAction(action)))
      | _ => ()
      };
    EvalRequest.request(
      worker_request^,
      ~pos_of_key=Fn.id,
      ~dispatch,
      ~on_timeout=
        List.iter(~f=((key, _)) =>
          dispatch(key, UpdateResult(ResultFail(Timeout)))
        ),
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
      (~inject: Update.t => Ui_effect.t(unit), ~selection: t, model: Model.t)
      : cursor(Update.t) => {
    switch (selection) {
    | TextBox => Cursor.empty
    | Prelude(s) =>
      let+ a =
        CellEditor.Selection.get_cursor_info(
          ~inject=a => inject(Prelude(a)),
          ~selection=s,
          model.cells.prelude,
        );
      Update.Prelude(a);
    | Lemmas(s) =>
      let+ a =
        CellEditor.Selection.get_cursor_info(
          ~inject=a => inject(Lemmas(a)),
          ~selection=s,
          model.cells.lemmas,
        );
      Update.Lemmas(a);
    | Theorem(s) =>
      let+ a =
        CellEditor.Selection.get_cursor_info(
          ~inject=a => inject(Theorem(a)),
          ~selection=s,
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
