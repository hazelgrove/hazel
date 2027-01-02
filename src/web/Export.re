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

let parse_all = data => data |> Yojson.Safe.from_string |> all_of_yojson;

/* Some files omit Documentation or Configuration. Announce omissions
   only once we know the rest of the file can be applied. */
let optional = (name, data, prepare): Store.prepared =>
  String.is_empty(data)
    ? Ok(
        () =>
          Store.report(
            "No " ++ name ++ " in the file. Kept the existing " ++ name ++ ".",
          ),
      )
    : prepare(data);

let prepare_import =
    (~import_log, data, ~exercise_specs, ~tutorial_lessons): Store.prepared => {
  open Result.Syntax;
  let* all = Store.decode("the export file", parse_all, data);
  let* settings =
    switch (Settings.Store.t_of_sexp(Sexplib.Sexp.of_string(all.settings))) {
    | settings => Ok(settings)
    | exception (Settings.Store.Unsupported_format(message)) =>
      Error(message)
    | exception _ => Error("Could not read settings.")
    };
  let* explain =
    Store.sexp(
      "Explain This",
      ExplainThisModel.Store.t_of_sexp,
      all.explainThisModel,
    );
  let* scratch = ScratchMode.Persist.prepare_import("scratch", all.scratch);
  let* doc =
    optional(
      "documentation",
      all.documentation,
      ScratchMode.Persist.prepare_import("doc"),
    );
  let* config =
    optional("configuration", all.configuration, data =>
      Store.sexp(
        "configuration",
        ConfigurationMode.StoreConfig.t_of_sexp,
        data,
      )
      |> Result.map(~f=(value, ()) =>
           ConfigurationMode.StoreConfig.save(value)
         )
    );
  let* exercises =
    ExercisesMode.Store.prepare_import(all.exercise, ~exercise_specs);
  let+ lessons =
    TutorialsMode.Store.prepare_import(all.tutorial, ~tutorial_lessons);
  () => {
    Settings.Store.save(settings);
    ExplainThisModel.Store.save(explain);
    scratch();
    doc();
    config();
    exercises();
    lessons();
    import_log(all.log);
  };
};

let import_all = (~import_log, data, ~exercise_specs, ~tutorial_lessons) =>
  prepare_import(~import_log, data, ~exercise_specs, ~tutorial_lessons)
  |> Store.commit;

let import_just_log = (data: string) => parse_all(data).log;
