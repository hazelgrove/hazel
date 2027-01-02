open Util;

[@deriving yojson]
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
  let configuration = ConfigurationMode.StoreConfig.export();
  let tutorial =
    TutorialsMode.Store.export(~settings=core_settings, ~instructor_mode);
  let exercise =
    ExercisesMode.Store.export(~settings=core_settings, ~instructor_mode);
  {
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

let to_json = all => ExportFormat.write(yojson_of_all(all));
let read = (file, decode) =>
  ExportFormat.read(json => decode(all_of_yojson(json)), file);
let parse_all = file => read(file, Fn.id);

let export_all = (~settings, ~instructor_mode, ~log) =>
  mk_all(~core_settings=settings, ~instructor_mode, ~log) |> to_json;

/* A submission stores each component as text. Decode them all before
   any write, including the save of the page that is about to be replaced.
   Page supplies the log reader since its actions are part of a log. */
let prepare_import =
    (~prepare_log, ~exercise_specs, ~tutorial_lessons, all: all) => {
  let settings = Settings.Store.decode(all.settings);
  let explain = ExplainThisModel.Store.decode(all.explainThisModel);
  let scratch = ScratchMode.Persist.decode(all.scratch);
  let documentation =
    String.is_empty(all.documentation)
      ? None : Some(ScratchMode.Persist.decode(all.documentation));
  let configuration =
    String.is_empty(all.configuration)
      ? None : Some(ConfigurationMode.StoreConfig.decode(all.configuration));
  let instructor_mode = settings.instructor_mode;
  let exercises =
    ExercisesMode.Store.prepare_import(
      ~settings,
      all.exercise,
      ~exercise_specs,
      ~instructor_mode,
    );
  let tutorials =
    TutorialsMode.Store.prepare_import(
      ~settings=settings.core,
      all.tutorial,
      ~tutorial_lessons,
      ~instructor_mode,
    );
  let log = prepare_log(all.log);
  () => {
    Settings.Store.save(settings);
    ExplainThisModel.Store.save(explain);
    ScratchMode.Persist.import_all("scratch", scratch);
    Option.iter(documentation, ~f=ScratchMode.Persist.import_all("doc"));
    Option.iter(configuration, ~f=ConfigurationMode.StoreConfig.save);
    exercises();
    tutorials();
    log();
  };
};
