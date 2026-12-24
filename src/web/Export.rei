[@deriving (show({ with_path: false }), sexp, yojson)]
type all = {
  settings: string,
  explainThisModel: string,
  scratch: string,
  tutorial: string,
  exercise: string,
  documentation: string,
  [@default ""]
  configuration: string,
  log: string,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type all_public = {
  settings: string,
  scratch: string,
  exercise: string,
  tutorial: string,
  log: string,
};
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
let import_all:
  (
    ~import_log: string => unit,
    Keyless.File.t,
    ~exercise_specs: list(ExercisesMode.Model.exercise_spec),
    ~tutorial_specs: list(Tutorial.p(Haz3lcore.Zipper.t))
  ) =>
  unit;
let import_just_log: Keyless.File.t => string;
