open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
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
exception Unsupported_format(string);
/* Check the whole file before importing any section. The command-line
   grader reads this same envelope. */
let version = Haz3lcore.PersistentZipper.version;
let yojson_of_all = all =>
  switch (yojson_of_all(all)) {
  | `Assoc(fields) => `Assoc([("version", `Int(version)), ...fields])
  | _ => assert(false)
  };
let all_of_yojson = json =>
  switch (json) {
  | `Assoc(fields)
      when
        Poly.equal(
          List.Assoc.find(fields, "version", ~equal=String.equal),
          Some(`Int(version)),
        ) =>
    all_of_yojson(
      `Assoc(List.Assoc.remove(fields, "version", ~equal=String.equal)),
    )
  | _ =>
    raise(
      Unsupported_format(
        "Unsupported Hazel export. Expected version "
        ++ string_of_int(version),
      ),
    )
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

let export_all = (~settings, ~instructor_mode, ~log) => {
  mk_all(~core_settings=settings, ~instructor_mode, ~log) |> yojson_of_all;
};

let parse_all = (data: string): all =>
  data |> Yojson.Safe.from_string |> all_of_yojson;

let import_all =
    (~import_log: string => unit, data, ~exercise_specs, ~tutorial_lessons) => {
  let all = parse_all(data);
  Settings.Store.import(all.settings);
  let settings = Settings.Store.load();
  ExplainThisModel.Store.import(all.explainThisModel);
  let instructor_mode = settings.instructor_mode;
  ScratchMode.Persist.import_all("scratch", all.scratch);
  if (!String.equal(all.documentation, "")) {
    ScratchMode.Persist.import_all("doc", all.documentation);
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
