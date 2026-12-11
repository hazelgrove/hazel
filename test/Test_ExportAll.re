open Alcotest;
open Web;

/* Export All / Import All must carry every slide the app shows: the
   Configuration slides, and the Documentation derivation slides even when
   Documentation mode has never been opened (no slide meta stored yet). */

let settings = Language.CoreSettings.on;

let export = () =>
  Export.mk_all(~core_settings=settings, ~instructor_mode=false, ~log="");

let import = (all: Export.all) =>
  Export.import_all(
    ~import_log=_ => (),
    all |> Export.yojson_of_all |> Yojson.Safe.to_string,
    ~exercise_specs=ExerciseSettings.exercises,
    ~tutorial_specs=TutorialSettings.lessons,
  );

let doc_names = (documentation: string): list(string) => {
  let (_, slides) =
    documentation
    |> Sexplib.Sexp.of_string
    |> ScratchMode.Model.persistent_of_sexp;
  List.map(~f=(sp: ScratchMode.Scratchpad.persistent) => sp.name, slides);
};

let derivation_doc_slides_exported = () => {
  HazelDB.kv_clear();
  let names = doc_names(export().documentation);
  List.iter(
    ~f=
      drv =>
        check(
          bool,
          drv ++ " is exported",
          true,
          List.mem(names, drv, ~equal=String.equal),
        ),
    Init.documentation_drv_slide_names(),
  );
};

let derivation_doc_slides_round_trip = () => {
  HazelDB.kv_clear();
  let all = export();
  HazelDB.kv_clear();
  import(all);
  let m = Editors.Store.load_documentation(~settings);
  let kinds =
    List.map(
      ~f=
        (sp: ScratchMode.Scratchpad.t) =>
          ScratchMode.Persist.load_scratchpad(~settings, "doc", sp.name),
      m.scratchpads,
    );
  List.iter(
    ~f=
      drv =>
        check(
          bool,
          drv ++ " is a derivation slide after import",
          true,
          List.exists(
            ~f=
              (sp: ScratchMode.Scratchpad.t) =>
                String.equal(sp.name, drv)
                && (
                  switch (sp.kind) {
                  | Drv(_) => true
                  | Code(_) => false
                  }
                ),
            kinds,
          ),
        ),
    Init.documentation_drv_slide_names(),
  );
};

let configuration_round_trips = () => {
  HazelDB.kv_clear();
  let (_, slides) = ConfigurationMode.StoreConfig.default();
  /* an edited config: the Shortcuts slide emptied and made current */
  let edited = (
    1,
    List.map(
      ~f=
        ((key, slide)) =>
          String.equal(
            key,
            ConfigurationMode.Model.persistence_key(Shortcuts),
          )
            ? (key, None) : (key, slide),
      slides,
    ),
  );
  ConfigurationMode.StoreConfig.save(edited);
  let all = export();
  HazelDB.kv_clear();
  import(all);
  check(
    string,
    "configuration survives export + import",
    ConfigurationMode.StoreConfig.serialize(edited),
    ConfigurationMode.StoreConfig.export(),
  );
};

/* exports made before the configuration field existed still import */
let pre_configuration_export_imports = () => {
  HazelDB.kv_clear();
  let json =
    export()
    |> Export.yojson_of_all
    |> (
      fun
      | `Assoc(fields) =>
        `Assoc(
          List.filter(
            ~f=((k, _)) => !String.equal(k, "configuration"),
            fields,
          ),
        )
      | j => j
    );
  let all = Export.all_of_yojson(json);
  check(string, "configuration defaults to empty", "", all.configuration);
};

let tests = (
  "ExportAll",
  [
    test_case(
      "derivation doc slides are exported before Documentation is opened",
      `Quick,
      derivation_doc_slides_exported,
    ),
    test_case(
      "derivation doc slides survive export + import",
      `Quick,
      derivation_doc_slides_round_trip,
    ),
    test_case(
      "configuration survives export + import",
      `Quick,
      configuration_round_trips,
    ),
    test_case(
      "exports without a configuration field still parse",
      `Quick,
      pre_configuration_export_imports,
    ),
  ],
);
