open Util;
open Poly;
/* This file handles the pagenation of Tutorial Mode, and switching between
   exercises. TutorialMode.re handles the actual exercise. */
/* This file follows conventions in [docs/ui-architecture.md] */
module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    current: int,
    exercises: list(TutorialMode.Model.t),
  };
  [@deriving (show({with_path: false}), sexp, yojson)]
  type persistent = {
    cur_exercise: Haz3lcore.Id.t,
    exercise_data: list((Haz3lcore.Id.t, TutorialMode.Model.persistent)),
  };
  let unpersist = (~settings, ~instructor_mode, persistent: persistent) => {
    let exercises =
      List.map2_exn(
        persistent.exercise_data |> List.map(~f=snd),
        TutorialSettings.lessons,
        ~f=TutorialMode.Model.unpersist(~settings, ~instructor_mode),
      );
    let current =
      ListUtil.findi_opt(
        (spec: Tutorial.spec) => spec.id == persistent.cur_exercise,
        TutorialSettings.lessons,
      )
      |> Option.map(~f=fst)
      |> Option.value(~default=0);
    {
      current,
      exercises,
    };
  };
  let get_current = (m: t) => List.nth_exn(m.exercises, m.current);
  /* The raw title, never return_title -- that one appends " ✔". */
  let paths = (m: t): list(SlidePath.t) =>
    List.map(
      ~f=(e: TutorialMode.Model.t) => Tutorial.path_of(e.editors),
      m.exercises,
    );

  let map_editors =
      (
        ~editor: Haz3lcore.Editor.t => Haz3lcore.Editor.t,
        ~cell: CellEditor.Model.t => CellEditor.Model.t,
        model: t,
      )
      : t => {
    ...model,
    exercises:
      List.map(
        model.exercises,
        ~f=TutorialMode.Model.map_editors(~editor, ~cell),
      ),
  };
};
module StoreTutorialKey =
  Store.F({
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = Haz3lcore.Id.t;
    /* Lesson 0, so keep "Basics / Holes" first in Slides.re. */
    let default = () =>
      List.nth_exn(TutorialSettings.lessons, 0) |> Tutorial.id_of;
    let key = Store.CurrentTutorial;
  });
module Store = {
  let save_exercise = (exercise: TutorialMode.Model.t, ~instructor_mode) => {
    let key = Tutorial.id_of(exercise.editors);
    let value = TutorialMode.Model.persist(exercise, ~instructor_mode);
    module S =
      Store.F({
        [@deriving (show({with_path: false}), sexp, yojson)]
        type t = TutorialMode.Model.persistent;
        let default = () => failwith("default should not be used in save");
        let key = Store.Tutorial(key);
      });
    S.save(value);
  };
  let init_exercise = (~settings, spec, ~instructor_mode) => {
    let key = Tutorial.id_of(spec);
    let exercise =
      TutorialMode.Model.of_spec(spec, ~settings, ~instructor_mode);
    save_exercise(exercise, ~instructor_mode);
    StoreTutorialKey.save(key);
    exercise;
  };
  let load_exercise =
      (~settings, key, spec, ~instructor_mode): TutorialMode.Model.persistent => {
    module S =
      Store.F({
        [@deriving (show({with_path: false}), sexp, yojson)]
        type t = TutorialMode.Model.persistent;
        let default = () =>
          spec
          |> TutorialMode.Model.of_spec(~settings, ~instructor_mode)
          |> TutorialMode.Model.persist(~instructor_mode);
        let key = Store.Tutorial(key);
      });
    S.load();
  };
  let save = (model: Model.t, ~instructor_mode) => {
    let exercise = List.nth_exn(model.exercises, model.current);
    save_exercise(exercise, ~instructor_mode);
    let key =
      List.nth_exn(TutorialSettings.lessons, model.current) |> Tutorial.id_of;
    StoreTutorialKey.save(key);
  };
  [@deriving (show({with_path: false}), sexp, yojson)]
  type exercise_export = Model.persistent;
  let load = (~settings, ~instructor_mode): Model.persistent => {
    let cur_exercise = StoreTutorialKey.load();
    let exercise_data =
      List.map(
        ~f=
          spec => {
            let key = Tutorial.id_of(spec);
            (key, load_exercise(~settings, key, spec, ~instructor_mode));
          },
        TutorialSettings.lessons,
      );
    {
      cur_exercise,
      exercise_data,
    };
  };
  let export = (~settings, ~instructor_mode) =>
    {
      cur_exercise: StoreTutorialKey.load(),
      exercise_data:
        List.map(
          ~f=
            spec => {
              let key = Tutorial.id_of(spec);
              (key, load_exercise(~settings, key, spec, ~instructor_mode));
            },
          TutorialSettings.lessons,
        ),
    }
    |> sexp_of_exercise_export
    |> Sexplib.Sexp.to_string;

  let import = (~settings, data, ~tutorial_specs, ~instructor_mode) => {
    let exercise_export =
      data |> Sexplib.Sexp.of_string |> exercise_export_of_sexp;
    StoreTutorialKey.save(exercise_export.cur_exercise);
    List.iter(
      ~f=
        ((key, value)) => {
          let n =
            ListUtil.findi_opt(
              spec => Tutorial.id_of(spec) == key,
              tutorial_specs,
            )
            |> Option.value_exn
            |> fst;
          let spec = List.nth_exn(tutorial_specs, n);
          save_exercise(
            value
            |> TutorialMode.Model.unpersist(
                 ~settings,
                 ~instructor_mode,
                 _,
                 spec,
               ),
            ~instructor_mode,
          );
        },
      exercise_export.exercise_data,
    );
  };

  let reset = (~settings, ~instructor_mode) => {
    let _ = StoreTutorialKey.reset();
    List.iter(
      ~f=
        spec => {
          let _ = init_exercise(~settings, spec, ~instructor_mode);
          ();
        },
      TutorialSettings.lessons,
    );
  };
};
module Update = {
  open Updated;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | SwitchExercise(int)
    | Tutorial(TutorialMode.Update.t)
    | ExportModule
    | ExportSubmission
    | ExportTransitionary;

  let export_exercise_module = (exercises: Model.t): unit => {
    let exercise = Model.get_current(exercises);
    let module_name = exercise.editors.module_name;
    let filename = exercise.editors.module_name ++ ".ml";
    let content_type = "text/plain";
    let contents =
      Tutorial.export_module(module_name, {eds: exercise.editors});
    JsUtil.download_string_file(~filename, ~content_type, ~contents);
  };
  let export_submission = (~globals: Globals.t) =>
    globals.get_log_and(log => {
      let data =
        globals.export_all(
          ~settings=globals.settings.core,
          ~instructor_mode=globals.settings.instructor_mode,
          ~log,
        );
      JsUtil.download_json(TutorialSettings.filename, data);
    });
  let export_transitionary = (exercises: Model.t) => {
    let exercise = Model.get_current(exercises);
    // .ml files because show uses OCaml syntax (dune handles seamlessly)
    let module_name = exercise.editors.module_name;
    let filename = exercise.editors.module_name ++ ".ml";
    let content_type = "text/plain";
    let contents =
      Tutorial.export_transitionary_module(
        module_name,
        {eds: exercise.editors},
      );
    JsUtil.download_string_file(~filename, ~content_type, ~contents);
  };

  let update =
      (~globals: Globals.t, ~schedule_action, action: t, model: Model.t) => {
    switch (action) {
    | Tutorial(TutorialMode.Update.MoveToNextExercise) =>
      WorkerClient.cancel();
      Model.{
        current:
          SlidePath.step_in_folder(
            ~current=model.current,
            ~by=1,
            Model.paths(model),
          ),
        exercises: model.exercises,
      }
      |> return(~historic=false);
    | Tutorial(TutorialMode.Update.MoveToPrevExercise) =>
      WorkerClient.cancel();
      Model.{
        current:
          SlidePath.step_in_folder(
            ~current=model.current,
            ~by=-1,
            Model.paths(model),
          ),
        exercises: model.exercises,
      }
      |> return(~historic=false);

    | Tutorial(action) =>
      let current = List.nth_exn(model.exercises, model.current);
      let* new_current =
        TutorialMode.Update.update(
          ~settings=globals.settings,
          ~schedule_action,
          action,
          current,
        );
      let new_exercises =
        ListUtil.put_nth(model.current, new_current, model.exercises);
      Model.{
        current: model.current,
        exercises: new_exercises,
      };
    | SwitchExercise(n) =>
      WorkerClient.cancel();
      Model.{
        current: n,
        exercises: model.exercises,
      }
      |> return(~historic=false);
    | ExportModule =>
      Store.save(~instructor_mode=globals.settings.instructor_mode, model);
      export_exercise_module(model);
      model |> return_quiet;
    | ExportSubmission =>
      Store.save(~instructor_mode=globals.settings.instructor_mode, model);
      export_submission(~globals);
      model |> return_quiet;
    | ExportTransitionary =>
      Store.save(~instructor_mode=globals.settings.instructor_mode, model);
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
    let exercise =
      TutorialMode.Update.calculate(
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~schedule_action=a => schedule_action(Tutorial(a)),
        List.nth_exn(model.exercises, model.current),
      );
    Model.{
      current: model.current,
      exercises: ListUtil.put_nth(model.current, exercise, model.exercises),
    };
  };
};
module Selection = {
  open Cursor;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = TutorialMode.Selection.t;
  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection, model: Model.t)
      : cursor(Update.t) => {
    let+ ci =
      TutorialMode.Selection.get_cursor_info(
        ~inject=a => inject(Tutorial(a)),
        ~selection,
        List.nth_exn(model.exercises, model.current),
      );
    Update.Tutorial(ci);
  };
  let jump_to_tile =
      (~settings, tile, model: Model.t): option((Update.t, t)) =>
    TutorialMode.Selection.jump_to_tile(
      ~settings,
      tile,
      List.nth_exn(model.exercises, model.current),
    )
    |> Option.map(~f=((x, y)) => (Update.Tutorial(x), y));
};

module View = {
  open Widgets;
  open Js_of_ocaml;

  let view = (~globals: Globals.t, ~inject: Update.t => 'a, model: Model.t) => {
    let current = List.nth_exn(model.exercises, model.current);
    /* First/last within the current lesson's folder, not the whole list: the
       arrows walk one folder and the last lesson of a folder shows the
       completion message instead of a next arrow. */
    let {index_in_folder, folder_size}: SlidePath.folder_position =
      SlidePath.folder_position(~current=model.current, Model.paths(model));
    TutorialMode.View.view(
      ~globals,
      ~inject=a => inject(Update.Tutorial(a)),
      ~is_first=index_in_folder == 0,
      ~is_last=index_in_folder == folder_size - 1,
      current,
    );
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
            inject(Tutorial(ResetTutorial));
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
      NutMenu.item_group("File", [export_submission, import_submission]);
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
    TutorialSettings.show_instructor
      ? [
        Widgets.toggle(
          "🎓", ~tooltip="Toggle Instructor Mode", instructor_mode, _ =>
          inject(Globals.Update.Set(InstructorMode))
        ),
      ]
      : [];

  let top_bar = (~globals: Globals.t, ~inject: Update.t => 'a, model: Model.t) => {
    let titles =
      List.map(
        ~f=exercise => TutorialMode.Model.return_title(exercise),
        model.exercises,
      );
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
                SlidePath.step_in_folder(
                  ~current=model.current,
                  ~by=-1,
                  Model.paths(model),
                ),
              ),
            )
          | Next =>
            inject(
              Update.SwitchExercise(
                SlidePath.step_in_folder(
                  ~current=model.current,
                  ~by=1,
                  Model.paths(model),
                ),
              ),
            )
          | Add
          | Rename
          | Delete => Ui_effect.Ignore,
        ~indicator=
          EditorModeView.indicator_select(
            ~signal=i => inject(SwitchExercise(i)),
            model.current,
            List.map(~f=SlidePath.of_string, titles),
          ),
        (),
      );
    // };
  };
};
