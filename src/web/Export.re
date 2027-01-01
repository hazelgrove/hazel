open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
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

let mk_all = (~core_settings, ~instructor_mode, ~log) => {
  let settings = Settings.Store.export();
  let explainThisModel = ExplainThisModel.Store.export();
  /* same defaults the modes load with, so a never-visited mode still
     exports every slide it would show (incl. derivation doc slides) */
  let (scratch_current, scratch_names) = Editors.Store.scratch_defaults();
  let scratch =
    ScratchMode.Persist.export_all(
      "scratch",
      ~default_names=scratch_names,
      ~default_current=scratch_current,
    );
  let (doc_current, doc_names) = Editors.Store.doc_defaults();
  let documentation =
    ScratchMode.Persist.export_all(
      "doc",
      ~default_names=doc_names,
      ~default_current=doc_current,
    );
  /* A stored configuration may contain an unreadable editor. Export the
     configuration Hazel loads so this submission can be opened again. */
  let configuration =
    ConfigurationMode.StoreConfig.load()
    |> ConfigurationMode.StoreConfig.serialize;
  let tutorial =
    TutorialsMode.Store.export(~settings=core_settings, ~instructor_mode);
  let exercise =
    ExercisesMode.Store.export(~settings=core_settings, ~instructor_mode);
  {
    format: Haz3lcore.PersistentZipper.current_format,
    settings,
    explainThisModel,
    scratch,
    documentation,
    configuration,
    exercise,
    tutorial,
    log,
  };
};

let export_all = (~settings, ~instructor_mode, ~log) => {
  mk_all(~core_settings=settings, ~instructor_mode, ~log) |> yojson_of_all;
};

let parse_all = (data: string): all =>
  Updated.decode_import(
    data => data |> Yojson.Safe.from_string |> all_of_yojson,
    data,
  );

let import_all =
    (~import_log: string => unit, data, ~exercise_specs, ~tutorial_lessons) => {
  let all = parse_all(data);
  /* The JSON holds these sections as strings. Check the embedded editor
     formats before any part of the submission replaces saved work. */
  let optional = (decode, data) =>
    String.is_empty(data)
      ? None : Some(Updated.decode_sexp_import(decode, data));
  let slides = ScratchMode.Model.persistent_of_sexp;
  let scratch = Updated.decode_sexp_import(slides, all.scratch);
  let documentation = optional(slides, all.documentation);
  let configuration =
    optional(ConfigurationMode.StoreConfig.t_of_sexp, all.configuration);
  let exercise =
    Updated.decode_sexp_import(
      ExercisesMode.Store.exercise_export_of_sexp,
      all.exercise,
    );
  let tutorial =
    Updated.decode_sexp_import(
      TutorialsMode.Store.exercise_export_of_sexp,
      all.tutorial,
    );
  Settings.Store.import(all.settings);
  let settings = Settings.Store.load();
  ExplainThisModel.Store.import(all.explainThisModel);
  let instructor_mode = settings.instructor_mode;
  ScratchMode.Persist.import_all("scratch", scratch);
  Option.iter(documentation, ~f=ScratchMode.Persist.import_all("doc"));
  Option.iter(configuration, ~f=ConfigurationMode.StoreConfig.save);
  ExercisesMode.Store.import(
    ~settings,
    exercise,
    ~exercise_specs,
    ~instructor_mode,
  );
  TutorialsMode.Store.import(
    ~settings=settings.core,
    tutorial,
    ~tutorial_lessons,
    ~instructor_mode,
  );
  import_log(all.log);
};

let import_just_log = (data: string) => parse_all(data).log;
