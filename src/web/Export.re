open Util;

[@deriving yojson]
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

let to_json = all => yojson_of_all(all);
let read = (file, decode) =>
  ExportFormat.read(json => decode(all_of_yojson(json)), file);
let parse_all = file => read(file, Fn.id);

let export_all = (~settings, ~instructor_mode, ~log) =>
  mk_all(~core_settings=settings, ~instructor_mode, ~log) |> to_json;

let import_all =
    (
      ~import_log: string => unit,
      ~before=() => (),
      file,
      ~exercise_specs,
      ~tutorial_lessons,
    ) => {
  let (
    all,
    settings,
    exercises,
    tutorial,
    scratch,
    documentation,
    configuration,
  ) =
    read(
      file,
      all => {
        /* Decode every embedded editor before saving the current page. */
        let decode = (of_sexp, data) =>
          data |> Sexplib.Sexp.of_string |> of_sexp;
        let optional = (of_sexp, data) =>
          String.is_empty(data) ? None : Some(decode(of_sexp, data));
        let slides = ScratchMode.Model.persistent_of_sexp;
        (
          all,
          decode(Settings.Store.t_of_sexp, all.settings),
          ExercisesMode.Store.import(all.exercise, ~exercise_specs),
          decode(TutorialsMode.Store.exercise_export_of_sexp, all.tutorial),
          decode(slides, all.scratch),
          optional(slides, all.documentation),
          optional(
            ConfigurationMode.StoreConfig.t_of_sexp,
            all.configuration,
          ),
        );
      },
    );
  before();
  Settings.Store.save(settings);
  ExplainThisModel.Store.import(all.explainThisModel);
  let instructor_mode = settings.instructor_mode;
  ScratchMode.Persist.import_all("scratch", scratch);
  Option.iter(documentation, ~f=ScratchMode.Persist.import_all("doc"));
  Option.iter(configuration, ~f=ConfigurationMode.StoreConfig.save);
  exercises(~settings, ~instructor_mode);
  TutorialsMode.Store.import(
    ~settings=settings.core,
    tutorial,
    ~tutorial_lessons,
    ~instructor_mode,
  );
  import_log(all.log);
};

let import_just_log = file => parse_all(file).log;
