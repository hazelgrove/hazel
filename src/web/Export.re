open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type all = {
  version: int,
  settings: string,
  explainThisModel: string,
  scratch: string,
  tutorial: string,
  exercise: string,
  documentation: string,
  configuration: string,
  log: string,
};
exception Unsupported_format(string);
let version = 1;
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
  let configuration = ConfigurationMode.AgentStore.export_all();
  let tutorial =
    TutorialsMode.Store.export(~settings=core_settings, ~instructor_mode);
  let exercise =
    ExercisesMode.Store.export(~settings=core_settings, ~instructor_mode);
  {
    version,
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

/* Wrap the generated decoder so CLI grading, Import All and log replay
   check the same envelope before reading any part of the archive. */
let all_of_yojson = json =>
  switch (Yojson.Safe.Util.member("version", json)) {
  | `Int(v) when Int.equal(v, version) => all_of_yojson(json)
  /* JSON is external. Only this integer identifies a supported archive.
     A missing field yields null and must be rejected too. */
  | _ =>
    raise(
      Unsupported_format(
        "Unsupported Hazel export format. Expected version "
        ++ Int.to_string(version)
        ++ ".",
      ),
    )
  };

let parse_all = data => data |> Yojson.Safe.from_string |> all_of_yojson;

let import_all =
    (~import_log: string => unit, data, ~exercise_specs, ~tutorial_lessons) => {
  let all = parse_all(data);
  Settings.Store.import(all.settings);
  let settings = Settings.Store.load();
  ExplainThisModel.Store.import(all.explainThisModel);
  let instructor_mode = settings.instructor_mode;
  ScratchMode.Persist.import_all("scratch", all.scratch);
  ScratchMode.Persist.import_all("doc", all.documentation);
  ConfigurationMode.AgentStore.import_all(all.configuration);
  ExercisesMode.Store.import(
    ~settings,
    all.exercise,
    ~exercise_specs,
    ~instructor_mode,
  );
  TutorialsMode.Store.import(
    ~settings=settings.core,
    all.tutorial,
    ~tutorial_lessons,
    ~instructor_mode,
  );
  import_log(all.log);
};

let import_just_log = (data: string) => parse_all(data).log;
