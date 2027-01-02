type all = {
  settings: string,
  explainThisModel: string,
  scratch: string,
  tutorial: string,
  exercise: string,
  documentation: string,
  configuration: string,
  log: string,
};
let to_json: all => Yojson.Safe.t;
let read: (string, (all, ActionLog.Entry.s) => 'a) => 'a;
/* Replay starts from the last imported history, followed by later actions. */
let read_log: string => ActionLog.Entry.s;
let parse_all: string => (all, Settings.Model.t, ActionLog.Entry.s);
let mk_all:
  (
    ~core_settings: Language.CoreSettings.t,
    ~instructor_mode: bool,
    ~log: string
  ) =>
  all;
let export_all:
  (
    ~save: unit => unit,
    ~settings: Language.CoreSettings.t,
    ~instructor_mode: bool,
    ~log: string
  ) =>
  Ppx_yojson_conv_lib.Yojson.Safe.t;
let import_all:
  (
    ~import_log: ActionLog.Entry.s => unit,
    (all, Settings.Model.t, ActionLog.Entry.s),
    ~exercise_specs: list(ExercisesMode.Model.exercise_spec),
    ~tutorial_lessons: list(TutorialText.lesson)
  ) =>
  unit;
