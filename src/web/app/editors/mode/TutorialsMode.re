open Util;
open Poly;
/* This file handles the pagenation of Tutorial Mode, and switching between
   exercises. TutorialMode.re handles the actual exercise. */
/* This file follows conventions in [docs/ui-architecture.md] */
/* A lesson's editors, built on first use. The derived converters of the model
   force them, and nothing stores the model. */
module Deferred = {
  type t = Lazy.t(TutorialMode.Model.t);
  let pp = (fmt, t) => TutorialMode.Model.pp(fmt, Lazy.force(t));
  let sexp_of_t = t => TutorialMode.Model.sexp_of_t(Lazy.force(t));
  let t_of_sexp = s => Lazy.from_val(TutorialMode.Model.t_of_sexp(s));
  let yojson_of_t = t => TutorialMode.Model.yojson_of_t(Lazy.force(t));
  let t_of_yojson = j => Lazy.from_val(TutorialMode.Model.t_of_yojson(j));
};
/* What the menu needs of a lesson, beside its editors. */
module Exercise = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    title: string,
    model: Deferred.t,
  };
  let of_model = (model: TutorialMode.Model.t): t => {
    title: model.editors.title,
    model: Lazy.from_val(model),
  };
};
module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: int,
    /* One per lesson; a lesson's editors are built when it is first shown. */
    exercises: list(Exercise.t),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    cur_exercise: Haz3lcore.Id.t,
    exercise_data: list((Haz3lcore.Id.t, TutorialMode.Model.persistent)),
  };
  let unpersist = (~settings, ~instructor_mode, persistent: persistent) => {
    let exercises =
      List.map2_exn(
        persistent.exercise_data,
        TutorialSettings.lessons,
        ~f=((_, saved), lesson: TutorialText.lesson) =>
        Exercise.{
          title: lesson.title,
          model:
            lazy(
              TutorialMode.Model.unpersist(
                ~settings,
                ~instructor_mode,
                saved,
                Lazy.force(lesson.spec),
              )
            ),
        }
      );
    let current =
      List.findi(
        TutorialSettings.lessons, ~f=(_, lesson: TutorialText.lesson) =>
        lesson.id == persistent.cur_exercise
      )
      |> Option.value_map(~default=0, ~f=fst);
    {
      current,
      exercises,
    };
  };
  let get_current = (m: t) =>
    Lazy.force(List.nth_exn(m.exercises, m.current).model);
  let put_current = (m: t, exercise: TutorialMode.Model.t): t => {
    ...m,
    exercises:
      ListUtil.put_nth(m.current, Exercise.of_model(exercise), m.exercises),
  };
  /* The raw title, never return_title -- that one appends " ✔". */
  let paths = (m: t): list(SlidePath.t) =>
    List.map(
      ~f=(e: Exercise.t) => SlidePath.of_string(e.title),
      m.exercises,
    );
  /* A lesson not yet shown has run no tests, so its title has no " ✔". */
  let titles = (m: t): list(string) =>
    List.map(
      ~f=
        (e: Exercise.t) =>
          Lazy.is_val(e.model)
            ? TutorialMode.Model.return_title(Lazy.force(e.model)) : e.title,
      m.exercises,
    );

  module Slides = Store.Slides(Exercise);

  /* A lesson not yet built stays so: it has no editors to map. */
  let map_editors =
      (
        ~editor: Haz3lcore.Editor.t => Haz3lcore.Editor.t,
        ~cell: CellEditor.Model.t => CellEditor.Model.t,
        model: t,
      )
      : t => {
    current: model.current,
    exercises:
      Slides.map_caches(model.exercises, ~f=(e: Exercise.t) =>
        Lazy.is_val(e.model)
          ? Exercise.of_model(
              TutorialMode.Model.map_editors(
                ~editor,
                ~cell,
                Lazy.force(e.model),
              ),
            )
          : e
      ),
  };
};
module StoreTutorialKey =
  Store.F({
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = Haz3lcore.Id.t;
    /* Lesson 0, so keep "Basics / Holes" first in Slides.re. */
    let default = () => List.hd_exn(TutorialSettings.lessons).id;
    let key = Store.CurrentTutorial;
  });
module Store = {
  let save_exercise = (exercise: TutorialMode.Model.t) => {
    let key = Tutorial.id_of(exercise.editors);
    let value = TutorialMode.Model.persist(exercise);
    module S =
      Store.F({
        [@deriving (show({ with_path: false }), sexp, yojson)]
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
    save_exercise(exercise);
    StoreTutorialKey.save(key);
    exercise;
  };
  /* The saved work in a lesson, or `default` where there is none. */
  let load_exercise =
      (key, ~default as fallback): TutorialMode.Model.persistent => {
    module S =
      Store.F({
        [@deriving (show({ with_path: false }), sexp, yojson)]
        type t = TutorialMode.Model.persistent;
        let default = fallback;
        let key = Store.Tutorial(key);
      });
    S.load();
  };
  let save = (model: Model.t) => {
    save_exercise(Model.get_current(model));
    let key = List.nth_exn(TutorialSettings.lessons, model.current).id;
    StoreTutorialKey.save(key);
  };
  /* A lesson whose editors were never built was not edited. */
  let save_left = (~from: Model.t, to_: Model.t) =>
    Model.Slides.off_screen_unsaved(
      ~from=(from.current, from.exercises),
      (to_.current, to_.exercises),
    )
    |> List.iter(~f=(e: Exercise.t) =>
         if (Lazy.is_val(e.model)) {
           save_exercise(Lazy.force(e.model));
         }
       );

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exercise_export = Model.persistent;
  /* A lesson with no saved work has nothing to restore: unpersist takes its
     programs from the lesson. */
  let load = (): Model.persistent => {
    let cur_exercise = StoreTutorialKey.load();
    let exercise_data =
      List.map(
        ~f=
          (lesson: TutorialText.lesson) =>
            (lesson.id, load_exercise(lesson.id, ~default=() => [])),
        TutorialSettings.lessons,
      );
    {
      cur_exercise,
      exercise_data,
    };
  };
  /* An export holds every lesson's programs, saved or not; a student's holds
     only those a student can edit. */
  let export = (~settings, ~instructor_mode) =>
    {
      cur_exercise: StoreTutorialKey.load(),
      exercise_data:
        List.map(
          ~f=
            (lesson: TutorialText.lesson) => {
              let default = () =>
                Lazy.force(lesson.spec)
                |> TutorialMode.Model.of_spec(~settings, ~instructor_mode)
                |> TutorialMode.Model.persist;
              let programs =
                load_exercise(lesson.id, ~default)
                |> List.filter(~f=((pos, _)) =>
                     Tutorial.is_editable(pos, ~instructor_mode)
                   );
              (lesson.id, programs);
            },
          TutorialSettings.lessons,
        ),
    }
    |> sexp_of_exercise_export
    |> Sexplib.Sexp.to_string;

  let import = (~settings, data, ~tutorial_lessons, ~instructor_mode) => {
    let exercise_export =
      data |> Sexplib.Sexp.of_string |> exercise_export_of_sexp;
    StoreTutorialKey.save(exercise_export.cur_exercise);
    List.iter(
      ~f=
        ((key, value)) => {
          let lesson =
            List.find_exn(tutorial_lessons, ~f=(l: TutorialText.lesson) =>
              l.id == key
            );
          save_exercise(
            value
            |> TutorialMode.Model.unpersist(
                 ~settings,
                 ~instructor_mode,
                 _,
                 Lazy.force(lesson.spec),
               ),
          );
        },
      exercise_export.exercise_data,
    );
  };

  let reset = (~settings, ~instructor_mode) => {
    List.iter(
      ~f=
        (lesson: TutorialText.lesson) => {
          let spec = Lazy.force(lesson.spec);
          let _ = init_exercise(~settings, spec, ~instructor_mode);
          ();
        },
      TutorialSettings.lessons,
    );
    /* after the loop, which leaves each lesson it saves as the current one */
    let _ = StoreTutorialKey.reset();
    ();
  };
};
module Update = {
  open Updated;
  [@deriving (show({ with_path: false }), sexp, yojson)]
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
      Tutorial.export_module(module_name, { eds: exercise.editors });
    JsUtil.download_string_file(~filename, ~content_type, ~contents);
  };
  let export_transitionary = (exercises: Model.t) => {
    let exercise = Model.get_current(exercises);
    // .ml files because show uses OCaml syntax (dune handles seamlessly)
    let module_name = exercise.editors.module_name;
    let filename = exercise.editors.module_name ++ ".ml";
    let content_type = "text/plain";
    let contents =
      Tutorial.export_transitionary_module(
        module_name,
        { eds: exercise.editors },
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
      let current = Model.get_current(model);
      let* new_current =
        TutorialMode.Update.update(
          ~settings=globals.settings,
          ~schedule_action,
          action,
          current,
        );
      Model.put_current(model, new_current);
    | SwitchExercise(n) =>
      WorkerClient.cancel();
      Model.{
        current: n,
        exercises: model.exercises,
      }
      |> return(~historic=false);
    | ExportModule =>
      Store.save(model);
      export_exercise_module(model);
      model |> return_quiet;
    | ExportSubmission =>
      globals.export_submission(~filename=TutorialSettings.filename);
      model |> return_quiet;
    | ExportTransitionary =>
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
    let exercise =
      TutorialMode.Update.calculate(
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~schedule_action=a => schedule_action(Tutorial(a)),
        Model.get_current(model),
      );
    Model.put_current(model, exercise);
  };
};
module Selection = {
  open Cursor;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = TutorialMode.Selection.t;
  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection, model: Model.t)
      : cursor(Update.t) => {
    let+ ci =
      TutorialMode.Selection.get_cursor_info(
        ~inject=a => inject(Tutorial(a)),
        ~selection,
        Model.get_current(model),
      );
    Update.Tutorial(ci);
  };
  let jump_to_tile =
      (~settings, tile, model: Model.t): option((Update.t, t)) =>
    TutorialMode.Selection.jump_to_tile(
      ~settings,
      tile,
      Model.get_current(model),
    )
    |> Option.map(~f=((x, y)) => (Update.Tutorial(x), y));
};

module View = {
  open Widgets;
  open Js_of_ocaml;

  let view = (~globals: Globals.t, ~inject: Update.t => 'a, model: Model.t) => {
    let current = Model.get_current(model);
    /* First/last within the current lesson's folder, not the whole list: the
       arrows walk one folder and the last lesson of a folder shows the
       completion message instead of a next arrow. */
    let { index_in_folder, folder_size }: SlidePath.folder_position =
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
    let titles = Model.titles(model);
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
