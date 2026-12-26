open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type all = {
  settings: string,
  explainThisModel: string,
  scratch: string,
  tutorial: string,
  exercise: string,
  documentation: string,
  /* absent from exports that predate it */
  [@default ""]
  configuration: string,
  log: string,
};

// fallback for saved state prior to release of lang doc in 490F22
[@deriving (show({ with_path: false }), sexp, yojson)]
type all_public = {
  settings: string,
  scratch: string,
  exercise: string,
  tutorial: string,
  log: string,
};

let mk_all = (~core_settings, ~instructor_mode, ~log) => {
  let settings = Settings.Store.export();
  let explainThisModel = ExplainThisModel.Store.export();
  /* same defaults the modes load with, so a never-visited mode still
     exports every slide it would show (incl. derivation doc slides) */
  let (scratch_current, scratch_names) = Editors.Store.scratch_defaults();
  let scratch =
    SlideStore.export_all(
      Scratch,
      ~default_names=scratch_names,
      ~default_current=scratch_current,
    );
  let (doc_current, doc_names) = Editors.Store.doc_defaults();
  let documentation =
    SlideStore.export_all(
      Documentation,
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

let export_all = (~settings, ~instructor_mode, ~log) => {
  mk_all(~core_settings=settings, ~instructor_mode, ~log) |> yojson_of_all;
};

let parse_all = (data: string): all =>
  try(data |> Yojson.Safe.from_string |> all_of_yojson) {
  | _ =>
    let all_public = data |> Yojson.Safe.from_string |> all_public_of_yojson;
    {
      settings: all_public.settings,
      scratch: all_public.scratch,
      documentation: "",
      configuration: "",
      exercise: all_public.exercise,
      tutorial: all_public.tutorial,
      log: all_public.log,
      explainThisModel: "",
    };
  };

let import_all =
    (~import_log: string => unit, data, ~exercise_specs, ~tutorial_lessons) => {
  let all = parse_all(data);
  Settings.Store.import(all.settings);
  let settings = Settings.Store.load();
  ExplainThisModel.Store.import(all.explainThisModel);
  let instructor_mode = settings.instructor_mode;
  SlideStore.import_all(Scratch, all.scratch);
  if (!String.equal(all.documentation, "")) {
    SlideStore.import_all(Documentation, all.documentation);
  };
  if (!String.equal(all.configuration, "")) {
    ConfigurationMode.StoreConfig.import(all.configuration);
  };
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
