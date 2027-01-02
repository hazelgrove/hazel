open Util;

/* This file handles the pagenation of Exercise Mode, and switching between
   exercises. CodeExerciseMode.re / DerivationExerciseMode.re /
   TheoremExerciseMode.re handle the actual per-kind exercise logic. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exercise =
    | Code(CodeExerciseMode.Model.t)
    | Derivation(DerivationExerciseMode.Model.t)
    | Theorem(TheoremExerciseMode.Model.t);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: int,
    exercises: list(exercise),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exercise_spec = Exercise.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent_exercise =
    | PCode(CodeExerciseMode.Model.persistent)
    | PDerivation(DerivationExerciseMode.Model.persistent_exercise)
    | PTheorem(TheoremExerciseMode.Model.persistent);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type entries('a) = {
    cur_exercise: Haz3lcore.Id.t,
    exercise_data: list((Haz3lcore.Id.t, 'a)),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = entries(persistent_exercise);

  let persist_exercise = (exercise: exercise): persistent_exercise =>
    switch (exercise) {
    | Code(e) => PCode(CodeExerciseMode.Model.persist(e))
    | Derivation(e) =>
      PDerivation(DerivationExerciseMode.Model.persist_exercise(e))
    | Theorem(e) => PTheorem(TheoremExerciseMode.Model.persist(e))
    };

  let get_exercise_id = (exercise: exercise): Haz3lcore.Id.t =>
    switch (exercise) {
    | Code(e: CodeExerciseMode.Model.t) => e.editors.id
    | Derivation(e: DerivationExerciseMode.Model.t) => e.editors.id
    | Theorem(e: TheoremExerciseMode.Model.t) => e.id
    };

  let id_of_spec = (spec: exercise_spec): Haz3lcore.Id.t =>
    switch (spec) {
    | Code(s) => s.id
    | Derivation(s) => s.id
    | Theorem(s) => s.id
    };

  let exercise_of_spec =
      (~settings, ~instructor_mode, spec: exercise_spec): exercise =>
    switch (spec) {
    | Code(s) =>
      Code(CodeExerciseMode.Model.of_spec(~settings, ~instructor_mode, s))
    | Derivation(s) =>
      Derivation(
        DerivationExerciseMode.Model.of_spec(~settings, ~instructor_mode, s),
      )
    | Theorem(s) => Theorem(TheoremExerciseMode.Model.of_spec(s))
    };

  let restore_exercise =
      (
        ~settings,
        ~instructor_mode,
        spec: exercise_spec,
        persistent: persistent_exercise,
      )
      : option(exercise) =>
    switch (spec, persistent) {
    | (Code(s), PCode(p)) =>
      Some(Code(CodeExerciseMode.Model.unpersist(s, p)))
    | (Derivation(s), PDerivation(p)) =>
      Some(
        Derivation(
          DerivationExerciseMode.Model.unpersist_exercise(
            ~settings,
            ~instructor_mode,
            p,
            s,
          ),
        ),
      )
    | (Theorem(s), PTheorem(p)) =>
      Some(Theorem(TheoremExerciseMode.Model.unpersist(s, p)))
    | (Code(_), PDerivation(_) | PTheorem(_))
    | (Derivation(_), PCode(_) | PTheorem(_))
    | (Theorem(_), PCode(_) | PDerivation(_)) => None
    };

  /* Opening an exercise needs a default. Import must leave existing work
     alone if the answer belongs to a different kind of exercise. */
  let unpersist_exercise = (~settings, ~instructor_mode, spec, persistent) =>
    restore_exercise(~settings, ~instructor_mode, spec, persistent)
    |> Option.value_or_thunk(~default=() =>
         exercise_of_spec(~settings, ~instructor_mode, spec)
       );

  let unpersist = (~settings, ~instructor_mode, persistent: persistent) => {
    let specs = ExerciseSettings.exercises();
    let exercises =
      List.map2_exn(
        specs, // TODO: Move this
        persistent.exercise_data |> List.map(~f=snd),
        ~f=unpersist_exercise(~settings, ~instructor_mode),
      );
    let current =
      List.findi(specs, ~f=(_, spec: exercise_spec) =>
        Id.equal(id_of_spec(spec), persistent.cur_exercise)
      )
      |> Option.value_map(~default=0, ~f=fst);
    {
      current,
      exercises,
    };
  };

  let get_current = (m: t) => List.nth_exn(m.exercises, m.current);

  let get_exercise_module_name = (e: exercise): string =>
    switch (e) {
    | Code(e) => e.editors.module_name
    | Derivation(e) => e.editors.module_name
    | Theorem(e) => e.module_name
    };

  let module_name_or_default = (e: exercise): string => {
    let name =
      ExerciseText.sanitize_module_name(get_exercise_module_name(e));
    String.is_empty(name) ? "UnnamedExerciseModule" : name;
  };

  /* (filename, contents) of "Export Exercise Module": a code or theorem
     exercise's .hzt source, for hazel-programs/exercises/ (see
     ExerciseText); a derivation exercise's OCaml module. */
  let export_exercise_file =
      (~confirm, e: exercise): option((string, string)) => {
    let module_name = module_name_or_default(e);
    let to_hzt = ExerciseText.to_file(~confirm);
    switch (e) {
    | Code(c) =>
      to_hzt(
        Code(
          CodeExercise.map(
            {
              ...c.editors,
              module_name,
            },
            ed => ed.state.zipper,
            ed => ed.state.zipper,
          ),
        ),
      )
    | Theorem(t) =>
      to_hzt(
        Theorem({
          ...TheoremExerciseMode.Model.spec_of_t(t),
          module_name,
        }),
      )
    | Derivation(d) =>
      Some((
        module_name ++ ".ml",
        DerivationExercise.export_module({ eds: d.editors }),
      ))
    };
  };

  /* "Export Transitionary Exercise Module": a derivation exercise as
     program strings, to carry it across a Zipper.t change. Code and
     theorem exercises are text already (their "Export Exercise Module"
     survives the change), so they have no such export and the instructor
     menus only offer it for derivations. */
  let transitionary_export = (e: exercise) =>
    switch (e) {
    | Derivation(d) =>
      Some(
        () =>
          (
            module_name_or_default(e) ++ ".ml",
            DerivationExercise.export_transitionary_module(
              d.spec.module_name,
              { eds: d.editors },
            ),
          ),
      )
    | Code(_)
    | Theorem(_) => None
    };

  let has_transitionary_export = e =>
    Option.is_some(transitionary_export(e));
  let export_transitionary_file = e =>
    Option.map(transitionary_export(e), ~f=export => export());

  // Used for the assistant or something
  let get_editor = (model: t): CodeEditable.Model.t => {
    let current = List.nth_exn(model.exercises, model.current);
    switch (current) {
    | Code(e) => e.cells.user_impl.editor
    /* Setup cell's statics are computed from the stitched `prelude + setup`
       term, so using it here surfaces problems from both editors in the
       problems sidebar (matching how `user_impl` covers prelude + your_impl
       for code exercises). Line numbers for prelude ids will show as "L?"
       since this cell's measured only covers setup content. */
    | Derivation(e) => e.cells.setup.editor
    | Theorem(e) => e.cells.theorem.editor
    };
  };

  /* Editors whose problems should appear in the Problems sidebar, each
     paired with a display label shown as a section header when multiple
     groups are present. */
  let get_problem_editors =
      (~instructor_mode: bool, model: t)
      : list((option(string), list(CellEditor.Model.t))) => {
    let current = List.nth_exn(model.exercises, model.current);
    switch (current) {
    | Code(e) =>
      CodeExerciseMode.Model.get_problem_editors(~instructor_mode, e)
    | Derivation(e) =>
      DerivationExerciseMode.Model.get_problem_editors(~scratch_mode=false, e)
    | Theorem(e) => TheoremExerciseMode.Model.get_problem_editors(e)
    };
  };

  module Slides =
    Store.Slides({
      type t = exercise;
    });

  let map_editors =
      (
        ~editor: Haz3lcore.Editor.t => Haz3lcore.Editor.t,
        ~cell: CellEditor.Model.t => CellEditor.Model.t,
        model: t,
      )
      : t => {
    current: model.current,
    exercises:
      Slides.map_caches(
        model.exercises,
        ~f=
          fun
          | Code(e) =>
            Code(CodeExerciseMode.Model.map_editors(~editor, ~cell, e))
          | Derivation(e) =>
            Derivation(
              DerivationExerciseMode.Model.map_editors(~editor, ~cell, e),
            )
          | Theorem(e) =>
            Theorem(TheoremExerciseMode.Model.map_editors(~cell, e)),
      ),
  };
};

module StoreExerciseKey =
  Store.F({
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = Haz3lcore.Id.t;
    let default = () =>
      List.hd_exn(ExerciseSettings.exercises()) |> Model.id_of_spec;
    let key = Store.CurrentExercise;
  });

module Store = {
  module Entry = {
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = Model.persistent_exercise;
    let sexp_of_t = ExportFormat.write_sexp(sexp_of_t);
    let t_of_sexp = ExportFormat.read_sexp(t_of_sexp);
  };

  let save_exercise = (exercise: Model.exercise) => {
    let key = Model.get_exercise_id(exercise);
    let value = Model.persist_exercise(exercise);
    module S =
      Store.F({
        include Entry;
        let default = () => failwith("default should not be used in save");
        let key = Store.Exercise(key);
      });
    S.save(value);
  };

  let init_exercise = (~settings, spec, ~instructor_mode) => {
    let key = Model.id_of_spec(spec);
    let exercise = Model.exercise_of_spec(spec, ~settings, ~instructor_mode);
    save_exercise(exercise);
    StoreExerciseKey.save(key);
    exercise;
  };

  let load_exercise =
      (~settings, key, spec, ~instructor_mode): Model.persistent_exercise => {
    module S =
      Store.F({
        include Entry;
        let default = () =>
          spec
          |> Model.exercise_of_spec(~settings, ~instructor_mode)
          |> Model.persist_exercise;
        let key = Store.Exercise(key);
      });
    S.load();
  };

  let save = (model: Model.t) => {
    let exercise = List.nth_exn(model.exercises, model.current);
    let key = Model.get_exercise_id(exercise);
    save_exercise(exercise);
    StoreExerciseKey.save(key);
  };

  let save_left = (~from: Model.t, to_: Model.t) =>
    Model.Slides.off_screen_unsaved(
      ~from=(from.current, from.exercises),
      (to_.current, to_.exercises),
    )
    |> List.iter(~f=save_exercise);

  let write_export = saved =>
    ExportFormat.write_sexp(Model.sexp_of_persistent, saved)
    |> Sexplib.Sexp.to_string;

  /* Decode before the first write. A damaged answer still has a key
     for reporting, but an incompatible editor invalidates the file. */
  let decode_exercise = sexp =>
    switch (Result.try_with(() => Model.persistent_exercise_of_sexp(sexp))) {
    | Ok(answer) => Some(answer)
    | Error(Haz3lcore.PersistentZipper.Unsupported_format(_)) =>
      raise(ExportFormat.Refused)
    | Error(_) => None
    };
  let read_export = data =>
    data
    |> Sexplib.Sexp.of_string
    |> ExportFormat.read_sexp(Model.entries_of_sexp(decode_exercise));

  let load = (~settings, ~instructor_mode): Model.persistent => {
    let cur_exercise = StoreExerciseKey.load();
    let exercise_data =
      List.map(
        ~f=
          spec => {
            let key = Model.id_of_spec(spec);
            (key, load_exercise(~settings, key, spec, ~instructor_mode));
          },
        ExerciseSettings.exercises(),
      );
    {
      cur_exercise,
      exercise_data,
    };
  };

  let export = (~settings, ~instructor_mode) => {
    let exported =
        (spec: Model.exercise_spec, saved: Model.persistent_exercise)
        : Model.persistent_exercise =>
      switch (spec, saved) {
      | _ when instructor_mode => saved
      | (Code(_), PCode(saved)) => PCode(CodeExercise.students_part(saved))
      | (Derivation(_), PDerivation(saved)) =>
        PDerivation(DerivationExercise.students_part(saved))
      /* no instructor's edits to a theorem are saved */
      | (Theorem(_), PTheorem(_)) => saved
      /* saved work of another kind than the exercise's */
      | (
          Code(_) | Derivation(_) | Theorem(_),
          PCode(_) | PDerivation(_) | PTheorem(_),
        ) =>
        Model.exercise_of_spec(~settings, ~instructor_mode, spec)
        |> Model.persist_exercise
      };
    {
      cur_exercise: StoreExerciseKey.load(),
      exercise_data:
        List.map(
          ~f=
            spec => {
              let key = Model.id_of_spec(spec);
              (
                key,
                load_exercise(~settings, key, spec, ~instructor_mode)
                |> exported(spec),
              );
            },
          ExerciseSettings.exercises(),
        ),
    }
    |> write_export;
  };

  /* Import All validates the file before saving the page. Apply the
     answers only after the imported settings are available. */
  let import = (~report=print_endline, data, ~exercise_specs) => {
    let exercise_export = read_export(data);
    (~settings, ~instructor_mode) => {
      StoreExerciseKey.save(exercise_export.cur_exercise);
      List.iter(
        exercise_export.exercise_data,
        ~f=((key, value)) => {
          let restored =
            List.find(exercise_specs, ~f=spec =>
              Id.equal(Exercise.id_of(spec), key)
            )
            |> Option.bind(~f=spec =>
                 value
                 |> Option.bind(
                      ~f=
                        Model.restore_exercise(
                          ~settings,
                          ~instructor_mode,
                          spec,
                        ),
                    )
               );
          switch (restored) {
          | None =>
            report("Could not import exercise " ++ Id.to_string(key) ++ ".")
          | Some(exercise) => save_exercise(exercise)
          };
        },
      );
    };
  };

  let reset = (~settings, ~instructor_mode) => {
    let _ = StoreExerciseKey.reset();
    List.iter(
      ~f=
        spec => {
          let _ = init_exercise(~settings, spec, ~instructor_mode);
          ();
        },
      ExerciseSettings.exercises(),
    );
  };
};

module Update = {
  open Updated;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | SwitchExercise(int)
    | Exercise(CodeExerciseMode.Update.t)
    | Derivation(DerivationExerciseMode.Update.t)
    | TheoremExercise(TheoremExerciseMode.Update.t)
    | ResetExercise
    | ExportModule
    | ExportSubmission
    | ExportTransitionary;
  let download = file =>
    Option.iter(file, ~f=((filename, contents)) =>
      JsUtil.download_string_file(
        ~filename,
        ~content_type="text/plain",
        ~contents,
      )
    );

  let export_exercise_module = exercises =>
    download(
      Model.export_exercise_file(
        ~confirm=JsUtil.confirm,
        Model.get_current(exercises),
      ),
    );

  let export_transitionary = exercises =>
    download(Model.export_transitionary_file(Model.get_current(exercises)));

  let update =
      (~globals: Globals.t, ~schedule_action, action: t, model: Model.t) => {
    switch (Model.get_current(model), action) {
    | (Code(ex), Exercise(action)) =>
      let* new_current =
        CodeExerciseMode.Update.update(
          ~settings=globals.settings,
          ~schedule_action,
          action,
          ex,
        );
      let new_exercises =
        ListUtil.put_nth(
          model.current,
          Model.Code(new_current),
          model.exercises,
        );
      Model.{
        current: model.current,
        exercises: new_exercises,
      };
    | (_, Exercise(_)) => model |> raise_invalid_action
    | (Theorem(ex), TheoremExercise(action)) =>
      let* new_current =
        TheoremExerciseMode.Update.update(
          ~settings=globals.settings,
          action,
          ex,
        );
      let new_exercises =
        ListUtil.put_nth(
          model.current,
          Model.Theorem(new_current),
          model.exercises,
        );
      Model.{
        current: model.current,
        exercises: new_exercises,
      };
    | (_, TheoremExercise(_)) => model |> raise_invalid_action
    | (Derivation(ex), Derivation(action)) =>
      let* new_current =
        DerivationExerciseMode.Update.update(
          ~settings=globals.settings,
          ~schedule_action,
          action,
          ex,
        );
      let new_exercises =
        ListUtil.put_nth(
          model.current,
          Model.Derivation(new_current),
          model.exercises,
        );
      Model.{
        current: model.current,
        exercises: new_exercises,
      };
    | (_, Derivation(_)) => model |> raise_invalid_action
    | (Code(_) | Derivation(_) | Theorem(_), ResetExercise) =>
      WorkerClient.cancel();
      /* Rebuild the current exercise from its registered spec, whatever
         its kind. `exercises` is index-aligned with
         `ExerciseSettings.exercises()` (see `Model.unpersist`). */
      let spec = List.nth_exn(ExerciseSettings.exercises(), model.current);
      let exercise =
        Model.exercise_of_spec(
          ~settings=globals.settings.core,
          ~instructor_mode=globals.settings.instructor_mode,
          spec,
        );
      Model.{
        current: model.current,
        exercises: ListUtil.put_nth(model.current, exercise, model.exercises),
      }
      |> return;
    | (_, SwitchExercise(n)) =>
      WorkerClient.cancel();
      Model.{
        current: n,
        exercises: model.exercises,
      }
      |> return(~historic=false);
    | (_, ExportModule) =>
      Store.save(model);
      export_exercise_module(model);
      model |> return_quiet;
    | (_, ExportSubmission) =>
      globals.export_submission(~filename=ExerciseSettings.filename);
      model |> return_quiet;
    | (_, ExportTransitionary) =>
      Store.save(model);
      export_transitionary(model);
      model |> return_quiet;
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
    let current_exercise = Model.get_current(model);
    let current_exercise =
      switch (current_exercise) {
      | Code(ex) =>
        Model.Code(
          CodeExerciseMode.Update.calculate(
            ~settings,
            ~autoprobe_mode,
            ~is_edited,
            ~schedule_action=a => schedule_action(Exercise(a)),
            ex,
          ),
        )
      | Derivation(ex) =>
        Model.Derivation(
          DerivationExerciseMode.Update.calculate(
            ~settings,
            ~autoprobe_mode,
            ~is_edited,
            ~schedule_action=a => schedule_action(Derivation(a)),
            ex,
          ),
        )
      | Theorem(ex) =>
        Model.Theorem(
          TheoremExerciseMode.Update.calculate(
            ~settings,
            ~autoprobe_mode,
            ~is_edited,
            ~schedule_action=a => schedule_action(TheoremExercise(a)),
            ex,
          ),
        )
      };
    Model.{
      current: model.current,
      exercises:
        ListUtil.put_nth(model.current, current_exercise, model.exercises),
    };
  };
};

module Selection = {
  open Cursor;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Code(CodeExerciseMode.Selection.t)
    | Derivation(DerivationExerciseMode.Selection.t)
    | TheoremExercise(TheoremExerciseMode.Selection.t);

  /* Pair a selection with the exercise it can address. */
  let resolve = (selection: t, model: Model.t) =>
    switch (Model.get_current(model), selection) {
    | (Code(e), Code(s)) => Some(`Code((e, s)))
    | (Derivation(e), Derivation(s)) => Some(`Derivation((e, s)))
    | (Theorem(e), TheoremExercise(s)) => Some(`Theorem((e, s)))
    | (Code(_), Derivation(_) | TheoremExercise(_))
    | (Derivation(_), Code(_) | TheoremExercise(_))
    | (Theorem(_), Code(_) | Derivation(_)) => None
    };

  let fits = (selection, model) =>
    Option.is_some(resolve(selection, model));

  let clamp = (~selection: t, model: Model.t): t =>
    switch (resolve(selection, model)) {
    | Some(`Derivation(e, s)) =>
      Derivation(DerivationExerciseMode.Selection.clamp(~selection=s, e))
    | Some(`Code(_) | `Theorem(_))
    | None => selection
    };

  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection, model: Model.t)
      : cursor(Update.t) => {
    let cursor =
      switch (resolve(selection, model)) {
      | Some(`Code(e, selection)) =>
        let+ ci =
          CodeExerciseMode.Selection.get_cursor_info(
            ~inject=a => inject(Exercise(a)),
            ~selection,
            e,
          );
        Update.Exercise(ci);
      | Some(`Derivation(e, selection)) =>
        let+ ci =
          DerivationExerciseMode.Selection.get_cursor_info(
            ~inject=a => inject(Derivation(a)),
            ~selection,
            e,
          );
        Update.Derivation(ci);
      | Some(`Theorem(e, selection)) =>
        let+ ci =
          TheoremExerciseMode.Selection.get_cursor_info(
            ~inject=a => inject(TheoremExercise(a)),
            ~selection,
            e,
          );
        Update.TheoremExercise(ci);
      | None => Cursor.empty
      };
    cursor
    |> Cursor.with_actions(
         [
           ContextualAction.of_shortcut(
             ~action=inject(ExportSubmission),
             ExportSubmission,
           ),
         ]
         @ (
           if (ExerciseSettings.show_instructor) {
             [
               ContextualAction.of_shortcut(
                 ~action=inject(ExportModule),
                 ExportExerciseModule,
               ),
             ]
             @ (
               if (Model.has_transitionary_export(Model.get_current(model))) {
                 [
                   ContextualAction.of_shortcut(
                     ~action=inject(ExportTransitionary),
                     ExportTransitionaryExerciseModule,
                   ),
                 ];
               } else {
                 [];
               }
             );
           } else {
             [];
           }
         ),
       );
  };

  let jump_to_tile =
      (~settings, tile, model: Model.t): option((Update.t, t)) => {
    let current = List.nth_exn(model.exercises, model.current);
    switch (current) {
    | Code(e) =>
      CodeExerciseMode.Selection.jump_to_tile(~settings, tile, e)
      |> Option.map(~f=((x, y)) => (Update.Exercise(x), Code(y)))
    | Derivation(e) =>
      DerivationExerciseMode.Selection.jump_to_tile(~settings, tile, e)
      |> Option.map(~f=((x, y)) => (Update.Derivation(x), Derivation(y)))
    | Theorem(e) =>
      TheoremExerciseMode.Selection.jump_to_tile(tile, e)
      |> Option.map(~f=((x, y)) =>
           (Update.TheoremExercise(x), TheoremExercise(y))
         )
    };
  };

  let get_derivation_info = (~selection: t, model: Model.t) => {
    switch (resolve(selection, model)) {
    | Some(`Derivation(e, sel)) =>
      DerivationExerciseMode.Selection.get_derivation_info(~selection=sel, e)
    | Some(`Code(_) | `Theorem(_))
    | None => None
    };
  };

  /* The cell a fresh visit to the current exercise selects: the first one
     a student can edit (the read-only Prelude comes before it). */
  let default_selection = (model: Model.t): t => {
    let current = Model.get_current(model);
    switch (current) {
    | Code(_) =>
      Code(
        Cell(
          CodeExercise.YourTestsValidation,
          CellEditor.Selection.MainEditor,
        ),
      )
    | Derivation(_) =>
      Derivation(
        InCell(DerivationExercise.Setup, CellEditor.Selection.MainEditor),
      )
    | Theorem(_) => TheoremExercise(Lemmas(CellEditor.Selection.MainEditor))
    };
  };
};

module View = {
  open Widgets;
  open Js_of_ocaml;

  let view =
      (
        ~globals: Globals.t,
        ~take_focus: Selection.t => 'a,
        ~inject: Update.t => 'a,
        ~inject_explainthis,
        ~selection: option(Selection.t),
        model: Model.t,
      ) => {
    let current = List.nth_exn(model.exercises, model.current);
    switch (current) {
    | Code(current) =>
      CodeExerciseMode.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(s) => take_focus(Code(s)),
        ~inject=a => inject(Update.Exercise(a)),
        ~inject_explainthis,
        ~selection=
          switch (selection) {
          | Some(Code(s)) => Some(s)
          | _ => None
          },
        current,
      )
    | Derivation(current) =>
      DerivationExerciseMode.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(s) => take_focus(Derivation(s)),
        ~inject=a => inject(Update.Derivation(a)),
        ~inject_explainthis,
        ~selection=
          switch (selection) {
          | Some(Derivation(s)) => Some(s)
          | _ => None
          },
        current,
      )
    | Theorem(current) =>
      TheoremExerciseMode.View.view(
        ~globals,
        ~take_focus=s => take_focus(TheoremExercise(s)),
        ~inject=a => inject(Update.TheoremExercise(a)),
        ~inject_explainthis,
        ~selection=
          switch (selection) {
          | Some(TheoremExercise(s)) => Some(s)
          | _ => None
          },
        current,
      )
    };
  };

  let file_menu =
      (~globals: Globals.t, ~inject: Update.t => 'a, model: Model.t) => {
    let reset_button =
      Widgets.button_named(
        Icons.trash,
        _ => {
          let confirmed =
            JsUtil.confirm(
              "Are you SURE you want to reset this exercise? You will lose any existing code that you have written, and course staff have no way to restore it!",
            );
          if (confirmed) {
            inject(ResetExercise);
          } else {
            Virtual_dom.Vdom.Effect.Ignore;
          };
        },
        ~tooltip="Reset Exercise",
      );

    let instructor_export =
      Widgets.button_named(
        Icons.export,
        _ => inject(ExportModule),
        ~tooltip="Export Exercise Module",
      );

    let instructor_transitionary_export =
      Widgets.button_named(
        Icons.export,
        _ => {inject(ExportTransitionary)},
        ~tooltip="Export Transitionary Exercise Module",
      );

    let export_submission =
      Widgets.button_named(
        Icons.star,
        _ => inject(ExportSubmission),
        ~tooltip="Export Submission",
      );

    let import_submission =
      Widgets.file_select_button_named(
        "import-submission",
        Icons.import,
        file => {
          switch (file) {
          | None => Virtual_dom.Vdom.Effect.Ignore
          | Some(file) => globals.inject_global(InitImportAll(file))
          }
        },
        ~tooltip="Import Submission",
      );
    let import_logs =
      Widgets.file_select_button_named(
        "import-logs",
        Icons.import,
        file => {
          switch (file) {
          | None => Virtual_dom.Vdom.Effect.Ignore
          | Some(file) => globals.inject_global(Log(InitImport(file)))
          }
        },
        ~tooltip="Import Logs",
      );

    let reset_hazel =
      button_named(
        Icons.bomb,
        _ => {
          let confirmed =
            JsUtil.confirm(
              "Are you SURE you want to reset Hazel to its initial state? You will lose any existing code that you have written, and course staff have no way to restore it!",
            );
          if (confirmed) {
            HazelDB.clear_all();
            Dom_html.window##.location##reload;
          };
          Virtual_dom.Vdom.Effect.Ignore;
        },
        ~tooltip="Reset Hazel (LOSE ALL DATA)",
      );

    let reparse =
      button_named(
        Icons.backpack,
        _ => globals.inject_global(ActiveEditor(Reparse)),
        ~tooltip="Reparse Editor",
      );

    let file_group_exercises = () =>
      NutMenu.item_group(
        "File",
        [export_submission, import_submission, import_logs],
      );

    let reset_group_exercises = () =>
      NutMenu.item_group("Reset", [reset_button, reparse, reset_hazel]);

    let dev_group_exercises = () =>
      NutMenu.item_group(
        "Developer Export",
        Model.has_transitionary_export(Model.get_current(model))
          ? [instructor_export, instructor_transitionary_export]
          : [instructor_export],
      );

    if (globals.settings.instructor_mode) {
      [
        file_group_exercises(),
        reset_group_exercises(),
        dev_group_exercises(),
      ];
    } else {
      [file_group_exercises(), reset_group_exercises()];
    };
  };

  let instructor_toggle = (~inject, ~instructor_mode) =>
    ExerciseSettings.show_instructor
      ? [
        Widgets.toggle(
          "🎓", ~tooltip="Toggle Instructor Mode", instructor_mode, _ =>
          inject(Globals.Update.Set(InstructorMode))
        ),
      ]
      : [];

  let top_bar = (~globals: Globals.t, ~inject: Update.t => 'a, model: Model.t) =>
    instructor_toggle(
      ~inject=globals.inject_global,
      ~instructor_mode=globals.settings.instructor_mode,
    )
    @ EditorModeView.view(
        ~edit_buttons=false,
        ~nav_buttons=true,
        ~signal=
          fun
          | Previous =>
            inject(
              Update.SwitchExercise(
                (model.current + List.length(model.exercises) - 1)
                mod List.length(model.exercises),
              ),
            )
          | Next =>
            inject(
              Update.SwitchExercise(
                (model.current + 1) mod List.length(model.exercises),
              ),
            )
          | Add
          | Rename
          | Delete => Ui_effect.Ignore,
        ~indicator=
          EditorModeView.indicator_n(
            model.current,
            List.length(model.exercises),
          ),
        (),
      );
};
