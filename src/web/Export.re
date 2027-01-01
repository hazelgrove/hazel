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
exception Invalid_format(string);
let report_invalid_format = message => {
  open Js_of_ocaml;
  let alert: Js.optdef(Js.Unsafe.any) =
    Js.Unsafe.get(Dom_html.window, "alert");
  if (Js.Optdef.test(alert)) {
    Dom_html.window##alert(Js.string(message));
  } else {
    prerr_endline(message);
  };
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
  try(data |> Yojson.Safe.from_string |> all_of_yojson) {
  | _ =>
    raise(
      Invalid_format(
        Printf.sprintf(
          "Cannot read this file. Expected Hazel export format %d.",
          Haz3lcore.PersistentZipper.current_format,
        ),
      ),
    )
  };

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
