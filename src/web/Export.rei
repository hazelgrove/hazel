type all = {
  format: Haz3lcore.PersistentZipper.format,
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
let read: (string, all => 'a) => 'a;

let mk_all:
  (
    ~core_settings: Language.CoreSettings.t,
    ~instructor_mode: bool,
    ~log: string
  ) =>
  all;
let export_all:
  (~settings: 'a, ~instructor_mode: bool, ~log: string) =>
  Ppx_yojson_conv_lib.Yojson.Safe.t;
let parse_all: string => all;
let import_all:
  (
    ~import_log: string => unit,
    ~before: unit => unit=?,
    string,
    ~exercise_specs: list(ExercisesMode.Model.exercise_spec),
    ~tutorial_lessons: list(TutorialText.lesson)
  ) =>
  unit;
let import_just_log: string => string;
