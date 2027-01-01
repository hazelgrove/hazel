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
    | Theorem(e: TheoremExerciseMode.Model.t) => e.spec.id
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

  /* Once paired, every consumer sees the assignment and answer of the same kind. */
  type matched_answer =
    | CodeAnswer(CodeExercise.spec, CodeExerciseMode.Model.persistent)
    | DerivationAnswer(
        DerivationExercise.spec,
        DerivationExerciseMode.Model.persistent_exercise,
      )
    | TheoremAnswer(
        TheoremExercise.spec,
        TheoremExerciseMode.Model.persistent,
      );

  let match_answer = (spec: exercise_spec, answer: persistent_exercise) =>
    switch (spec, answer) {
    | (Code(s), PCode(p)) => Some(CodeAnswer(s, p))
    | (Derivation(s), PDerivation(p)) => Some(DerivationAnswer(s, p))
    | (Theorem(s), PTheorem(p)) => Some(TheoremAnswer(s, p))
    | (Code(_), PDerivation(_) | PTheorem(_))
    | (Derivation(_), PCode(_) | PTheorem(_))
    | (Theorem(_), PCode(_) | PDerivation(_)) => None
    };

  let unpersist_matching = (~settings, ~instructor_mode, spec, answer) =>
    match_answer(spec, answer)
    |> Option.map(
         ~f=
           fun
           | CodeAnswer(s, p) =>
             Code(CodeExerciseMode.Model.unpersist(s, p))
           | DerivationAnswer(s, p) =>
             Derivation(
               DerivationExerciseMode.Model.unpersist_exercise(
                 ~settings,
                 ~instructor_mode,
                 p,
                 s,
               ),
             )
           | TheoremAnswer(s, p) =>
             Theorem(TheoremExerciseMode.Model.unpersist(s, p)),
       );

  let unpersist_exercise =
      (
        ~settings,
        ~instructor_mode,
        spec: exercise_spec,
        persistent: persistent_exercise,
      )
      : exercise =>
    switch (unpersist_matching(~settings, ~instructor_mode, spec, persistent)) {
    | Some(exercise) => exercise
    | None => exercise_of_spec(~settings, ~instructor_mode, spec)
    };

  let unpersist = (~settings, ~instructor_mode, persistent: persistent) => {
    let exercises =
      List.map2_exn(
        ExerciseSettings.exercises, // TODO: Move this
        persistent.exercise_data |> List.map(~f=snd),
        ~f=unpersist_exercise(~settings, ~instructor_mode),
      );
    let current =
      List.findi(ExerciseSettings.exercises, ~f=(_, spec: exercise_spec) =>
        Id.equal(id_of_spec(spec), persistent.cur_exercise)
      )
      |> Option.value_map(~default=0, ~f=fst);
    {
      current,
      exercises,
    };
  };

  let get_current = (m: t) => List.nth_exn(m.exercises, m.current);

  /* `restored`, a state from the undo history, with the title, module name and
     prompt editors open as they are now in `live`, and closed where `live` does
     not have the exercise. */
  let with_present_editing = (~live: option(t), restored: t): t => {
    let exercise = (e: exercise): exercise => {
      let now =
        Option.bind(live, ~f=(live: t) =>
          List.find(live.exercises, ~f=l =>
            Id.equal(get_exercise_id(l), get_exercise_id(e))
          )
        );
      switch (e, now) {
      | (Code(c), now) =>
        let editing_flags =
          switch (now) {
          | Some(Code(l)) => l.editing_flags
          | Some(Derivation(_) | Theorem(_))
          | None => CodeExerciseMode.Model.editing_flags_false
          };
        Poly.equal(c.editing_flags, editing_flags)
          ? e
          : Code({
              ...c,
              editing_flags,
            });
      | (Derivation(d), now) =>
        let editing_flags =
          switch (now) {
          | Some(Derivation(l)) => l.editing_flags
          | Some(Code(_) | Theorem(_))
          | None => DerivationExerciseMode.Model.editing_flags_false
          };
        Poly.equal(d.editing_flags, editing_flags)
          ? e
          : Derivation({
              ...d,
              editing_flags,
            });
      | (Theorem(t), now) =>
        let editing_flags =
          switch (now) {
          | Some(Theorem(l)) => l.editing_flags
          | Some(Code(_) | Derivation(_))
          | None => TheoremExerciseMode.Model.editing_flags_false
          };
        Poly.equal(t.editing_flags, editing_flags)
          ? e
          : Theorem({
              ...t,
              editing_flags,
            });
      };
    };
    let exercises = List.map(restored.exercises, ~f=exercise);
    List.for_all2_exn(exercises, restored.exercises, ~f=phys_equal)
      ? restored
      : {
        ...restored,
        exercises,
      };
  };

  let get_exercise_module_name = (e: exercise): string =>
    switch (e) {
    | Code(e) => e.editors.module_name
    | Derivation(e) => e.editors.module_name
    | Theorem(e) => e.module_name
    };

  let export_exercise_module = (e: exercise): string =>
    switch (e) {
    | Code(e) => CodeExercise.export_module({ eds: e.editors })
    | Derivation(e) => DerivationExercise.export_module({ eds: e.editors })
    | Theorem(t) => TheoremExerciseMode.Model.export_module(t)
    };

  let export_transitionary_module = (e: exercise): string =>
    switch (e) {
    | Code(e) =>
      CodeExercise.export_transitionary_module(
        e.editors.module_name,
        { eds: e.editors },
      )
    | Derivation(e) =>
      DerivationExercise.export_transitionary_module(
        e.editors.module_name,
        { eds: e.editors },
      )
    | Theorem(_) => "(* Theorem exercises do not have an exportable transitionary module *)\n"
    };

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
      : list((option(string), list(CodeEditable.Model.t))) => {
    let current = List.nth_exn(model.exercises, model.current);
    switch (current) {
    | Code(e) =>
      CodeExerciseMode.Model.get_problem_editors(~instructor_mode, e)
    | Derivation(e) =>
      DerivationExerciseMode.Model.get_problem_editors(~scratch_mode=false, e)
    | Theorem(e) => TheoremExerciseMode.Model.get_problem_editors(e)
    };
  };
};

module StoreExerciseKey =
  Store.F({
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = Haz3lcore.Id.t;
    let default = () =>
      List.hd_exn(ExerciseSettings.exercises) |> Model.id_of_spec;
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
    Store.off_screen_unsaved(
      ~from=(from.current, from.exercises),
      (to_.current, to_.exercises),
    )
    |> List.iter(~f=save_exercise);

  let write_export = saved =>
    ExportFormat.write_sexp(Model.sexp_of_persistent, saved)
    |> Sexplib.Sexp.to_string;

  /* Check the version, then read the keys before decoding answers so
     import and grading can identify an unreadable exercise. */
  let read_export = data =>
    data
    |> Sexplib.Sexp.of_string
    |> ExportFormat.read_sexp(Model.entries_of_sexp(Fn.id));

  let load = (~settings, ~instructor_mode): Model.persistent => {
    let cur_exercise = StoreExerciseKey.load();
    let exercise_data =
      List.map(
        ~f=
          spec => {
            let key = Model.id_of_spec(spec);
            (key, load_exercise(~settings, key, spec, ~instructor_mode));
          },
        ExerciseSettings.exercises,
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
      if (instructor_mode) {
        saved;
      } else {
        switch (Model.match_answer(spec, saved)) {
        | Some(CodeAnswer(_, p)) => PCode(CodeExercise.students_part(p))
        | Some(DerivationAnswer(_, p)) =>
          PDerivation(DerivationExercise.students_part(p))
        | Some(TheoremAnswer(_, p)) =>
          PTheorem(TheoremExerciseMode.Model.students_part(p))
        | None =>
          Model.exercise_of_spec(~settings, ~instructor_mode, spec)
          |> Model.persist_exercise
        };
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
          ExerciseSettings.exercises,
        ),
    }
    |> write_export;
  };

  /* A nested decoder such as Id.t_of_sexp can raise its own exception. */
  let decode_exercise = sexp =>
    switch (Result.try_with(() => Model.persistent_exercise_of_sexp(sexp))) {
    | Ok(value) => Some(value)
    | Error(Haz3lcore.PersistentZipper.Unsupported_format(_) as exn) =>
      raise(exn)
    /* An unreadable individual answer can still be skipped during import. */
    | Error(_) => None
    };

  /* Import All validates the file before saving the page. Apply the
     answers only after the imported settings are available. */
  let import = (~report=print_endline, data, ~exercise_specs) => {
    let exercise_export = read_export(data);
    /* Reject an incompatible saved editor before saving any page or answer. */
    let answers =
      List.map(exercise_export.exercise_data, ~f=((key, raw)) =>
        (key, decode_exercise(raw))
      );
    (~settings, ~instructor_mode) => {
      StoreExerciseKey.save(exercise_export.cur_exercise);
      List.iter(
        answers,
        ~f=((key, value)) => {
          let exercise =
            Option.both(
              List.find(exercise_specs, ~f=spec =>
                Id.equal(Model.id_of_spec(spec), key)
              ),
              value,
            )
            |> Option.bind(~f=((spec, value)) =>
                 Model.unpersist_matching(
                   ~settings,
                   ~instructor_mode,
                   spec,
                   value,
                 )
               );
          switch (exercise) {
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
      ExerciseSettings.exercises,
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
  let export_exercise_module = (exercises: Model.t): unit => {
    let exercise = Model.get_current(exercises);
    let module_name =
      StringUtil.isEmptyOrWhitespace(
        exercise |> Model.get_exercise_module_name,
      )
        ? "UnnamedExerciseModule" : exercise |> Model.get_exercise_module_name;
    let filename = module_name ++ ".ml";
    let content_type = "text/plain";
    let contents = Model.export_exercise_module(exercise);
    JsUtil.download_string_file(~filename, ~content_type, ~contents);
  };

  let export_transitionary = (exercises: Model.t) => {
    let exercise = Model.get_current(exercises);
    let module_name =
      StringUtil.isEmptyOrWhitespace(
        exercise |> Model.get_exercise_module_name,
      )
        ? "UnnamedExerciseModule" : exercise |> Model.get_exercise_module_name;
    // .ml files because show uses OCaml syntax (dune handles seamlessly)
    let filename = module_name ++ ".ml";
    let content_type = "text/plain";
    let contents = Model.export_transitionary_module(exercise);
    JsUtil.download_string_file(~filename, ~content_type, ~contents);
  };

  let without_rejected_steps = (~instructor_mode, model: Model.t): Model.t => {
    ...model,
    exercises:
      List.map(
        model.exercises,
        ~f=
          fun
          | Model.Code(m) =>
            Model.Code(
              CodeExerciseMode.Update.without_rejected_steps(
                ~instructor_mode,
                m,
              ),
            )
          | Derivation(m) =>
            Derivation(
              DerivationExerciseMode.Update.without_rejected_steps(
                ~instructor_mode,
                m,
              ),
            )
          | Theorem(m) =>
            Theorem(
              TheoremExerciseMode.Update.without_rejected_steps(
                ~instructor_mode,
                m,
              ),
            ),
      ),
  };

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
          ~scratch_mode=false,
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
         `ExerciseSettings.exercises` (see `Model.unpersist`). */
      let spec = List.nth_exn(ExerciseSettings.exercises, model.current);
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

  let clamp = (~selection: t, model: Model.t): t =>
    switch (selection) {
    | Derivation(s) =>
      switch (List.nth_exn(model.exercises, model.current)) {
      | Derivation(e) =>
        Derivation(DerivationExerciseMode.Selection.clamp(~selection=s, e))
      | Code(_)
      | Theorem(_) => selection
      }
    | Code(_)
    | TheoremExercise(_) => selection
    };

  let get_cursor_info =
      (
        ~settings: Settings.t,
        ~inject: Update.t => Ui_effect.t(unit),
        ~selection,
        model: Model.t,
      )
      : cursor(Update.t) => {
    let current = List.nth_exn(model.exercises, model.current);
    let cursor =
      switch (current, selection) {
      | (Code(e), Code(selection)) =>
        let+ ci =
          CodeExerciseMode.Selection.get_cursor_info(
            ~settings,
            ~inject=a => inject(Exercise(a)),
            ~selection,
            e,
          );
        Update.Exercise(ci);
      | (Code(_), _) => Cursor.empty
      | (Derivation(e), Derivation(selection)) =>
        let+ ci =
          DerivationExerciseMode.Selection.get_cursor_info(
            ~settings,
            ~inject=a => inject(Derivation(a)),
            ~scratch_mode=false,
            ~selection,
            e,
          );
        Update.Derivation(ci);
      | (Derivation(_), _) => Cursor.empty
      | (Theorem(e), TheoremExercise(selection)) =>
        let+ ci =
          TheoremExerciseMode.Selection.get_cursor_info(
            ~settings,
            ~inject=a => inject(TheoremExercise(a)),
            ~selection,
            e,
          );
        Update.TheoremExercise(ci);
      | (Theorem(_), _) => Cursor.empty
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
               ContextualAction.of_shortcut(
                 ~action=inject(ExportTransitionary),
                 ExportTransitionaryExerciseModule,
               ),
             ];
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
    let current = List.nth_exn(model.exercises, model.current);
    switch (selection, current) {
    | (Derivation(sel), Derivation(e)) =>
      DerivationExerciseMode.Selection.get_derivation_info(~selection=sel, e)
    | _ => None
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
        ~scratch_mode=false,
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

  let file_menu = (~globals: Globals.t, ~inject: Update.t => 'a, _: Model.t) => {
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
        [instructor_export, instructor_transitionary_export],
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
