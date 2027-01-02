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
let read_file = (file, decode) =>
  ExportFormat.read(json => decode(all_of_yojson(json)), file);

/* Replay can follow an earlier import. Check those actions too, before
   replacing the page or exporting a log that could not be replayed. */
let rec decode_log = data =>
  try({
    let entries = data |> Sexplib.Sexp.of_string |> ActionLog.Entry.s_of_sexp;
    List.iter(
      entries,
      ~f=
        fun
        | (_, Globals(FinishImportAll(Some(file)))) =>
          read_file(file, all => ignore(decode_log(all.log)))
        | (
            _,
            Globals(
              FinishImportAll(None) | SetFontMetrics(_) | Set(_) |
              SetAgentGlobals(_) |
              JumpToTile(_) |
              JumpToTileInActiveEditor(_) |
              InitImportAll(_) |
              ExportForInit |
              ActiveEditor(_) |
              Undo |
              Redo |
              Log(_) |
              SetMetaDown(_) |
              SetSettingsFilter(_) |
              UpdateVisibleRows(_) |
              Redraw |
              RethrowException |
              ClearException |
              RestoreLastKnownGood,
            ),
          )
        | (
            _,
            Editors(_) | ExplainThis(_) | MakeActive(_) | Benchmark(_) |
            Refresh |
            Start |
            Save,
          ) =>
          (),
    );
    entries;
  }) {
  | _ => raise(ExportFormat.Refused)
  };

let read = (file, decode) =>
  read_file(file, all => decode(all, decode_log(all.log)));

/* Check the settings version too, before saving the page or changing history. */
let parse_all = file =>
  read(file, (all, entries) => {
    (
      all,
      all.settings |> Sexplib.Sexp.of_string |> Settings.Store.t_of_sexp,
      entries,
    )
  });

let export_all = (~save, ~settings, ~instructor_mode, ~log) => {
  ignore(decode_log(log));
  save();
  mk_all(~core_settings=settings, ~instructor_mode, ~log) |> to_json;
};

let import_all =
    (
      ~import_log: ActionLog.Entry.s => unit,
      (all: all, settings, entries),
      ~exercise_specs,
      ~tutorial_lessons,
    ) => {
  Settings.Store.save(settings);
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
  import_log(entries);
};
