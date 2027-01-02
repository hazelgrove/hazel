open Haz3lcore;
open Virtual_dom.Vdom;
open Node;
open Poly;
// open ExplainThisUpdate;
// open Util;
/* The exercises mode interface for a single exercise. Composed of multiple editors and results. */
/* This file follows conventions in [docs/ui-architecture.md] */
module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    spec: Tutorial.spec, // The spec that the model will be reset to on ResetTutorial
    /* We keep a separate editors field below (even though each cell technically also has its own editor)
       for two reasons:
         1. There are two synced cells that have the same internal `editor` model
         2. The editors need to be `stitched` together before any cell calculations can be done */
    editors: Tutorial.p(Editor.t),
    cells: Tutorial.stitched(CellEditor.Model.t),
  };
  let of_spec = (~settings as _, ~instructor_mode as _: bool, spec) => {
    let editors =
      Tutorial.map(
        spec,
        Editor.Model.mk(~root=Exp),
        Editor.Model.mk(~root=Exp),
      );
    let term_item_to_cell = (item: Tutorial.TermItem.t): CellEditor.Model.t => {
      CellEditor.Model.mk(item.editor);
    };
    let cells =
      Tutorial.stitch_term(editors)
      |> Tutorial.map_stitched(_ => term_item_to_cell);
    {
      spec,
      editors,
      cells,
    };
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = Tutorial.persistent_tutorial_mode;

  /* Instructor mode decides what is shown and can be edited, not what is
     saved. */
  let persist = (exercise: t): persistent =>
    Tutorial.positioned_editors(exercise.editors)
    |> List.filter_map(~f=((pos, editor: Editor.t)) => {
         let zipper = editor.state.zipper;
         (
           switch (pos) {
           | Tutorial.HiddenTests =>
             PersistentZipper.persist_changed(
               ~original=exercise.spec.hidden_tests.tests,
               zipper,
             )
           | YourImpl => Some(PersistentZipper.persist(zipper))
           }
         )
         |> Option.map(~f=persisted => (pos, persisted));
       });

  let unpersist = (~instructor_mode, positioned_zippers, spec, ~settings) => {
    let saved = Tutorial.unpersist(positioned_zippers, spec);
    /* The editors hold the saved work; `spec` stays the lesson's own, which
       is what a reset restores. */
    let exercise = of_spec(~settings, ~instructor_mode, saved);
    {
      ...exercise,
      spec,
    };
  };

  let all_tests_passed = (exercise: t) => {
    let test_results =
      Tutorial.map_stitched(
        (_, cell_editor: CellEditor.Model.t) =>
          cell_editor.result |> EvalResult.Model.test_results,
        exercise.cells,
      );

    switch (Tutorial.get_stitched(HiddenTests, test_results)) {
    | Some(test_results) =>
      test_results.total > 0 && test_results.passing == test_results.total
    | _ => false
    };
  };
  let return_title = (exercise: t) =>
    if (all_tests_passed(exercise)) {
      exercise.editors.title ++ " ✔";
    } else {
      exercise.editors.title;
    };
};

module Update = {
  open Updated;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Editor(Tutorial.pos, CellEditor.Update.t)
    | RefreshStatics
    | ResetEditor(Tutorial.pos)
    | ResetTutorial
    | MoveToNextExercise
    | MoveToPrevExercise
    | Change_report_view;

  let update =
      (~settings: Settings.t, ~schedule_action as _, action, model: Model.t)
      : Updated.t(Model.t) => {
    let instructor_mode = settings.instructor_mode;
    switch (action) {
    // This MoveToNextExercise is only here so that Tutorial(TutorialMode.Update.MoveToNextExercise)
    // is called in TutorialsMode. This is a dummy update because this function requires Updated(Model.t)
    | MoveToNextExercise =>
      Updated.return_quiet({
        ...model,
        editors: {
          ...model.editors,
          show_report: model.editors.show_report,
        },
      })
    | MoveToPrevExercise =>
      Updated.return_quiet({
        ...model,
        editors: {
          ...model.editors,
          show_report: model.editors.show_report,
        },
      })
    | Editor(pos, MainEditor(action))
        when Tutorial.is_editable(pos, ~instructor_mode) =>
      // Redirect to editors
      let editor =
        Tutorial.main_editor_of_state(~selection=pos, model.editors);
      let check_rename = (ids, zipper) => {
        let proposed =
          Tutorial.put_main_editor(
            ~selection=pos,
            model.editors,
            {
              ...editor,
              state: {
                ...editor.state,
                zipper,
              },
            },
          );
        let before = Tutorial.stitch_term(model.editors);
        let after = Tutorial.stitch_term(proposed);
        Rename.check_programs(
          ids,
          [
            (before.user_impl.term, after.user_impl.term),
            (before.hidden_tests.term, after.hidden_tests.term),
          ],
        );
      };
      let cell =
        switch (Tutorial.get_stitched(pos, model.cells)) {
        | cell_editor => cell_editor
        | exception (Failure(_)) => CellEditor.Model.mk(editor)
        };
      let* new_code_editor =
        // Hack[Matt]: put Editor.t into a CodeEditor.t to use its update function
        {
          ...cell.editor,
          editor,
        }
        |> CodeEditable.Update.update(~check_rename, ~settings, action);
      {
        ...model,
        editors:
          Tutorial.put_main_editor(
            ~selection=pos,
            model.editors,
            new_code_editor.editor,
          ),
        cells:
          Tutorial.put_stitched(
            pos,
            model.cells,
            {
              ...cell,
              editor: new_code_editor,
            },
          ),
      };
    | Editor(pos, MainEditor(action)) =>
      switch (CodeSelectable.Update.convert_action(action)) {
      | Some(action) =>
        let editor =
          Tutorial.main_editor_of_state(~selection=pos, model.editors);
        let* new_editor =
          // Hack[Matt]: put Editor.t into a CodeSelectable.t to use its update function
          editor
          |> CodeSelectable.Model.mk
          |> CodeSelectable.Update.update(~settings, action);
        {
          ...model,
          editors:
            Tutorial.put_main_editor(
              ~selection=pos,
              model.editors,
              new_editor.editor,
            ),
        };
      | None => Updated.return_quiet(model)
      }
    | Editor(pos, ResultAction(result_action) as action)
        when
          Tutorial.is_editable(pos, ~instructor_mode)
          || EvalResult.Update.applies_to_read_only(result_action) =>
      let cell = Tutorial.get_stitched(pos, model.cells);
      let* new_cell = CellEditor.Update.update(~settings, action, cell);
      {
        ...model,
        cells: Tutorial.put_stitched(pos, model.cells, new_cell),
      };
    | Editor(_, ResultAction(_)) => Updated.raise_invalid_action(model) // TODO: I think this case should never happen
    | RefreshStatics =>
      CodeWithStatics.StaticsDebounce.force_on_next := true;
      model |> Updated.return_quiet(~recalculate=true);
    | ResetEditor(pos) =>
      let spec = Tutorial.main_editor_of_state(~selection=pos, model.spec);
      let new_editor = Editor.Model.mk(spec, ~root=Exp);
      {
        ...model,
        editors:
          Tutorial.put_main_editor(~selection=pos, model.editors, new_editor),
      }
      |> Updated.return;
    | ResetTutorial =>
      let new_editors =
        Tutorial.map(
          model.spec,
          Editor.Model.mk(~root=Exp),
          Editor.Model.mk(~root=Exp),
        );
      {
        ...model,
        editors: new_editors,
      }
      |> Updated.return;
    | Change_report_view =>
      Updated.return_quiet({
        ...model,
        editors: {
          ...model.editors,
          show_report: !model.editors.show_report,
        },
      })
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

    let stitched_elabs = Tutorial.stitch_term(model.editors);
    let worker_request = ref([]);
    let queue_worker = (pos, req_value: WorkerServer.Request.value) => {
      worker_request :=
        worker_request^ @ [(pos |> Tutorial.key_for_statics, req_value)];
    };
    let cells =
      Tutorial.map2_stitched(
        (
          pos,
          { term, editor }: Tutorial.TermItem.t,
          cell: CellEditor.Model.t,
        ) =>
          {
            editor: {
              editor,
              statics: cell.editor.statics,
              dynamics: EvalResult.Model.dynamics(cell.result),
              context_menu: cell.editor.context_menu,
            },
            result: cell.result,
          }
          |> CellEditor.Update.calculate(
               ~settings,
               ~autoprobe_mode,
               ~is_edited,
               ~statics_mode,
               ~queue_worker=Some(queue_worker(pos)),
               ~stitch=_ =>
               term
             ),
        stitched_elabs,
        model.cells,
      );
    EvalRequest.request(
      worker_request^,
      ~pos_of_key=Tutorial.pos_of_key,
      ~dispatch=
        (pos, action) =>
          schedule_action(Editor(pos, ResultAction(action))),
      ~on_timeout=
        _ =>
          ignore(
            Tutorial.map_stitched(
              (pos, _) =>
                schedule_action(
                  Editor(
                    pos,
                    ResultAction(UpdateResult(ResultFail(Timeout))),
                  ),
                ),
              model.cells,
            ),
          ),
    );
    /* The following section pulls statics back from cells into the editors
       There are many ad-hoc things about this code, including the fact that
       one of the editors is shown in two cells, so we arbitrarily choose which
       statics to take */
    let editors: Tutorial.p('a) = {
      let calculate =
        Editor.Update.calculate(~settings, ~autoprobe_mode, ~is_edited);
      {
        id: model.editors.id,
        title: model.editors.title,
        version: model.editors.version,
        module_name: model.editors.module_name,
        prompt: model.editors.prompt,
        your_impl:
          calculate(
            cells.user_impl.editor.statics,
            cells.user_impl.editor.dynamics,
            model.editors.your_impl,
          ),
        display_hint: model.editors.display_hint,
        task_reference: model.editors.task_reference,
        hidden_tests: {
          tests:
            calculate(
              cells.hidden_tests.editor.statics,
              cells.hidden_tests.editor.dynamics,
              model.editors.hidden_tests.tests,
            ),
          hints: model.editors.hidden_tests.hints,
        },
        solution: model.editors.solution,
        wrapper: model.editors.wrapper,
        show_report: model.editors.show_report,
        // syntax_tests: model.editors.syntax_tests,
      };
    };
    {
      spec: model.spec,
      editors,
      cells,
    };
  };
};

module Selection = {
  open Cursor;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Cell(Tutorial.pos, CellEditor.Selection.t)
    | TextBox;
  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection, model: Model.t)
      : cursor(Update.t) => {
    switch (selection) {
    | Cell(pos, s) =>
      switch (Tutorial.get_stitched(pos, model.cells)) {
      | cell_editor =>
        let+ a =
          CellEditor.Selection.get_cursor_info(
            ~inject=a => inject(Editor(pos, a)),
            ~selection=s,
            cell_editor,
          );
        Update.Editor(pos, a);
      | exception (Failure(_)) => empty
      }
    | TextBox => empty
    };
  };

  let jump_to_tile =
      (~settings: Settings.t, tile, model: Model.t): option((Update.t, t)) => {
    Tutorial.positioned_editors(model.editors)
    |> List.find(~f=((p, e: Editor.t)) =>
         Option.is_some(TermData.root_piece(tile, e.syntax.term_data))
         && Tutorial.is_editable(p, ~instructor_mode=settings.instructor_mode)
       )
    |> Option.map(~f=((pos, _)) =>
         (
           Update.Editor(
             pos,
             MainEditor(Perform(Move(Goal(TileId(tile))))),
           ),
           Cell(pos, CellEditor.Selection.MainEditor),
         )
       );
  };
};

module View = {
  type event =
    | MakeActive(Selection.t);

  type vis_marked('a) =
    | InstructorOnly(unit => 'a)
    | Always('a);
  let render_cells = (settings: Settings.t, v: list(vis_marked(Node.t))) => {
    List.filter_map(
      ~f=
        vis =>
          switch (vis) {
          | InstructorOnly(f) => settings.instructor_mode ? Some(f()) : None
          | Always(node) => Some(node)
          },
      v,
    );
  };
  /* Inline markers in a slide prompt, kept in the prompt text so a slide
   * stays plain data (no extra spec field):
   *   {{video:FILE}}  embeds a <video> player with src "img/FILE"
   *   {{no_editor}}   hides the implementation editor (text-only slide) */
  let no_editor_marker = "{{no_editor}}";
  let video_open = "{{video:";
  let video_close = "}}";

  let has_marker = (s: string, marker: string): bool =>
    switch (Util.StringUtil.plain_split(s, marker)) {
    | [_] => false
    | _ => true
    };

  let remove_all = (s: string, marker: string): string =>
    Util.StringUtil.plain_split(s, marker) |> String.concat(~sep="");

  type prompt_seg =
    | Text(string)
    | Video(string);

  /* An unclosed `{{video:` is left alone, as the text it literally is. */
  let split_video = (s: string): list(prompt_seg) =>
    switch (Util.StringUtil.plain_split(s, video_open)) {
    | [] => []
    | [before, ...opened] => [
        Text(before),
        ...List.concat_map(
             ~f=
               chunk =>
                 switch (Util.StringUtil.plain_split(chunk, video_close)) {
                 | [unclosed] => [Text(video_open ++ unclosed)]
                 | [file, ...after] => [
                     Video(String.strip(file)),
                     Text(String.concat(~sep=video_close, after)),
                   ]
                 | [] => []
                 },
             opened,
           ),
      ]
    };

  let video_node = (file: string): Node.t =>
    Node.create(
      "video",
      ~attrs=[
        Attr.create("src", "img/" ++ file),
        Attr.create("controls", ""),
        Attr.create("preload", "metadata"),
        Attr.create("playsinline", ""),
        Attr.classes(["tutorial-video"]),
      ],
      [],
    );

  /* A markdown header line whose text is exactly "Task" or "Tasks" (any
     level, case-insensitive). Used to split the prompt into preamble +
     tasks. */
  let is_tasks_header = (line: string): bool => {
    let t = String.strip(line);
    let rec count_hashes = i =>
      i < String.length(t) && Char.equal(t.[i], '#')
        ? count_hashes(i + 1) : i;
    let h = count_hashes(0);
    let rest =
      String.lowercase(
        String.strip(String.sub(t, ~pos=h, ~len=String.length(t) - h)),
      );
    h > 0 && (String.equal(rest, "task") || String.equal(rest, "tasks"));
  };

  /* Split a prompt into (preamble, optional tasks body) at the first
     "Task(s)" header. The preamble (everything before that header) stays
     inline; the tasks body (everything after the header line, the header
     itself dropped) is shown in a collapsible. No header => no tasks. */
  let split_tasks = (prompt: string) => {
    let rec go = (pre, rest): (string, option(string)) =>
      switch (rest) {
      | [] => (prompt, None)
      | [line, ...more] when is_tasks_header(line) => (
          String.strip(String.concat(~sep="\n", List.rev(pre))),
          Some(String.concat(~sep="\n", more)),
        )
      | [line, ...more] => go([line, ...pre], more)
      };
    go([], String.split(prompt, ~on='\n'));
  };

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => 'b,
        ~inject: Update.t => 'b,
        ~inject_explainthis: ExplainThisUpdate.update => 'b,
        ~selection: option(Selection.t),
        ~is_first: bool,
        ~is_last: bool,
        model: Model.t,
      ) => {
    let eds = model.editors;
    let text_only = has_marker(eds.prompt, no_editor_marker);
    /* Only "task" slides show the grading face + report icon. We use the
       slide's show_report flag (the immutable spec value, not the toggleable
       editor state) as the signal: task slides set it, exploration slides
       (whose only test is the default `test true end`) do not. */
    let show_task_ui = model.spec.show_report && !text_only;
    //let has_checkmark = Model.all_tests_passed(model);
    let { user_impl, hidden_tests }: Tutorial.stitched('a) = model.cells;

    let stitched_tests =
      Tutorial.map_stitched(
        (_, cell_editor: CellEditor.Model.t) =>
          cell_editor.result |> EvalResult.Model.test_results,
        model.cells,
      );
    let test_count =
      switch (Tutorial.get_stitched(HiddenTests, stitched_tests)) {
      | None => 0 /* No test cases */
      | Some(test_results) => test_results.total
      };
    let grading_report =
      TutorialGrading.GradingReport.mk(eds, ~stitched_tests);

    let editor_view =
        (
          ~caption: option(string)=?,
          ~subcaption: option(string)=?,
          ~result_kind=`NoResults,
          this_pos: Tutorial.pos,
          cell: CellEditor.Model.t,
        ) => {
      CellEditor.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(a) => signal(MakeActive(Cell(this_pos, a))),
        ~selected=
          switch (selection) {
          | Some(Cell(pos, s)) when pos == this_pos => Some(s)
          | _ => None
          },
        ~inject=a => inject(Editor(this_pos, a)),
        ~result_kind,
        ~caption=?
          Option.map(
            ~f=c => CellCommon.caption(c, ~rest=?subcaption),
            caption,
          ),
        /* the culling range is measured on the user cell; the instructor
           hidden-tests cell must not be culled with it */
        ~lines=true,
        ~cull=this_pos == Tutorial.YourImpl,
        cell,
      );
    };
    /* The breadcrumb in the top bar already names the folder, so the slide
       heading shows only the leaf of the lesson's SlidePath. */
    let title_view =
      CellCommon.title_cell(SlidePath.leaf(Tutorial.path_of(eds)));

    // let prompt_view =
    //   CellCommon.narrative_cell(
    //     div(~attrs=[Attr.class_("cell-prompt")], [eds.prompt]),
    //   );
    let render_markdown = (s: string) => {
      let render_seg =
        fun
        | Text(t) => {
            let (msg, _) =
              ExplainThis.mk_translation(
                ~globals,
                ~inject=inject_explainthis,
                t,
              );
            msg;
          }
        | Video(file) => [video_node(file)];
      List.concat_map(~f=render_seg, split_video(s));
    };
    let prompt_placeholder =
      String.equal(eds.prompt, "") ? "Empty Prompt" : eds.prompt;
    let prompt_clean = remove_all(prompt_placeholder, no_editor_marker);
    let (prompt_preamble, prompt_tasks) = split_tasks(prompt_clean);
    let prompt_view =
      div(
        ~attrs=[Attr.class_("cell-prompt")],
        [
          div(
            ~attrs=[Attr.class_("prompt-content")],
            render_markdown(prompt_preamble),
          ),
        ],
      );

    let prev_button_view =
      if (!is_first) {
        div(
          ~attrs=[Attr.class_("prev-button")],
          [Widgets.button(Icons.prev, _ => inject(MoveToPrevExercise))],
        );
      } else {
        div([]);
      };

    let your_impl_view = {
      Always(
        div(
          ~attrs=[Attr.class_("your-impl-wrapper")], // 🆕 Add this wrapper
          /* Probes-tutorial lessons show no bottom result -- probes are how
             those lessons surface values -- but keep the pass/fail sigils on
             test forms. Every other lesson keeps the result row. */
          [
            editor_view(
              YourImpl,
              user_impl,
              ~result_kind=
                Tutorial.is_probes_lesson(eds)
                  ? `TestSigilsOnly : `EvalResults,
            ),
          ],
        ),
      );
    };

    let hidden_tests_view =
      InstructorOnly(
        () => editor_view(HiddenTests, hidden_tests, ~caption="Hidden Tests"),
      );
    let tasks_view = (body: string) =>
      /* Like the hint, a native <details> whose open/closed state lives in
         the DOM; key by slide so it resets (collapsed) on slide switch
         rather than leaking one slide's expanded state onto the next. */
      details(
        ~key="tasks-" ++ eds.module_name,
        ~attrs=[Attr.class_("tasks-cell")],
        [
          summary(~attrs=[Attr.class_("tasks-title")], [text("📋 Tasks")]),
          div(
            ~attrs=[Attr.class_("tasks-content")],
            render_markdown(body),
          ),
        ],
      );
    let hint_view = {
      let hint_placeholder =
        String.equal(eds.display_hint, "")
          ? "No hints available." : eds.display_hint;
      let (msg, _) =
        ExplainThis.mk_translation(
          ~globals,
          ~inject=_ => (),
          hint_placeholder,
        );
      /* The open/closed state of a native <details> lives in the DOM
         node, and the vdom diff would reuse that node across slide
         switches, leaking one slide's expanded hint onto the next.
         Keying by slide forces a fresh (collapsed) element per slide. */
      details(
        ~key="hint-" ++ eds.module_name,
        ~attrs=[Attr.class_("hint-cell")],
        [
          summary(~attrs=[Attr.class_("hint-title")], [text("💡 Hint")]),
          div(~attrs=[Attr.class_("hint-content")], msg),
        ],
      );
    };
    let report_icon_view =
      div(
        ~attrs=[Attr.class_("checkmark-container")],
        [
          div(
            ~attrs=[Attr.class_("report-icon")],
            [
              Widgets.button(Icons.infoIcon, _ => inject(Change_report_view)),
            ],
          ),
        ],
      );
    let next_button_view =
      !is_last
        ? div(
            ~attrs=[Attr.class_("next-button")],
            [Widgets.button(Icons.next, _ => inject(MoveToNextExercise))],
          )
        : div(~attrs=[Attr.class_("done-message")], [text("Done! 🎉")]);

    let impl_grading_view =
      if (test_count > 0) {
        let checkmark_view =
          switch (Tutorial.get_stitched(HiddenTests, stitched_tests)) {
          | Some(test_results) =>
            let inner_result = hidden_tests.result.result;
            let result = inner_result |> Util.Calc.get_value;
            switch (result) {
            | ResultPending(_) =>
              div(
                ~attrs=[Attr.classes(["checkmark-grey", "pending"])],
                [text("🤔")],
              )
            | ResultFail(Timeout) =>
              div(
                ~attrs=[Attr.class_("checkmark-container")],
                [
                  div(~attrs=[Attr.class_("cross")], [text("✖")]),
                  div(
                    ~attrs=[Attr.class_("report-icon")],
                    [
                      Widgets.button(Icons.infoIcon, _ =>
                        inject(Change_report_view)
                      ),
                    ],
                  ),
                ],
              )
            | ResultOk(_) =>
              if (test_results.total == test_results.passing) {
                div(
                  ~attrs=[Attr.class_("checkmark-container")],
                  [div(~attrs=[Attr.class_("checkmark")], [text("🤩")])],
                );
              } else {
                div(~attrs=[Attr.class_("checkmark-grey")], [text("🤔")]);
              }
            | _ => div([])
            };
          | None => div([]) // No test results available yet
          };

        div([checkmark_view]);
      } else if (test_count > 1) {
        TutorialGrading.ImplGradingReport.view(
          ~signal_jump=
            id =>
              inject(
                Editor(
                  HiddenTests,
                  MainEditor(Perform(Move(Goal(TileId(id))))),
                ),
              ),
          ~report=grading_report.impl_grading_report,
          ~max_points=1,
        );
      } else {
        div(
          [] // Ensure nothing appears if test_count is 0
        );
      };
    [title_view, prompt_view]
    @ (
      switch (prompt_tasks) {
      | Some(body) => [tasks_view(body)]
      | None => []
      }
    )
    @ (String.equal(eds.display_hint, "") ? [] : [hint_view])
    @ render_cells(
        globals.settings,
        (text_only ? [] : [your_impl_view])
        @ [
          hidden_tests_view,
          Always(
            div(
              ~attrs=[],
              [
                div(
                  ~attrs=[Attr.class_("nav-buttons-row")],
                  [
                    prev_button_view,
                    div(
                      ~attrs=[Attr.class_("right-nav-cluster")],
                      show_task_ui
                        ? [
                          impl_grading_view,
                          report_icon_view,
                          next_button_view,
                        ]
                        : [next_button_view],
                    ),
                  ],
                ),
                eds.show_report
                  ? TutorialGrading.ImplGradingReport.view(
                      ~signal_jump=
                        id =>
                          inject(
                            Editor(
                              HiddenTests,
                              MainEditor(Perform(Move(Goal(TileId(id))))),
                            ),
                          ),
                      ~report=grading_report.impl_grading_report,
                      ~max_points=1,
                    )
                  : div([]),
              ],
            ),
          ),
        ],
      );
  };
};
