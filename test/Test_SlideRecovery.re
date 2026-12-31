open Alcotest;
open Web;
module P = ScratchMode.Persist;

let settings = Language.CoreSettings.on;
let truncated = () => {
  P.save_meta(
    "scratch",
    {
      current: 0,
      names: ["A", "B"],
    },
  );
  TestStore.save_code_slide("scratch", "B", "1");
  HazelDB.kv_save(P.slide_key("scratch", "A"), "(");
};

let bad_slide = () => {
  truncated();
  ignore(Editors.Store.load_scratch(~settings));
};

let bad_export = () => {
  truncated();
  ignore(P.export_all("scratch", ~default_names=[], ~default_current=0));
};

let bad_index = () => {
  P.save_meta(
    "scratch",
    {
      current: 1,
      names: ["A"],
    },
  );
  TestStore.save_code_slide("scratch", "A", "1");
  Editors.Store.load_scratch(~settings)
  |> P.hydrate_current(~settings, "scratch")
  |> ignore;
};

let incomplete =
  Failure(
    "Sexplib.Sexp.of_string: incomplete S-expression while in state Parsing_list: (",
  );
let damaged_import = () => {
  let file = {
    ...Test_LivePage.small_export(Off),
    tutorial: "(",
  };
  TestStore.save_code_slide("scratch", "A", "1");
  P.save_meta(
    "scratch",
    {
      current: 0,
      names: ["A"],
    },
  );
  check_raises("tutorial", incomplete, () =>
    Export.import_all(
      ~import_log=_ => (),
      file |> Export.yojson_of_all |> Yojson.Safe.to_string,
      ~exercise_specs=ExerciseSettings.exercises,
      ~tutorial_lessons=TutorialSettings.lessons,
    )
  );
  check(
    list(string),
    "scratch roster already replaced",
    ["empty"],
    (P.load_meta("scratch") |> Option.value_exn).names,
  );
};

let retired_lesson = () => {
  let id = Util.Id.mk_str("retired lesson");
  let data =
    TutorialsMode.Model.{
      cur_exercise: id,
      exercise_data: [(id, [])],
    }
    |> TutorialsMode.Store.sexp_of_exercise_export
    |> Sexplib.Sexp.to_string;
  check_raises(
    "retired lesson",
    Sexplib0.Sexp.Not_found_s(Atom("List.find_exn: not found")),
    () => TutorialsMode.Store.import(
      ~settings,
      data,
      ~tutorial_lessons=TutorialSettings.lessons,
      ~instructor_mode=false,
    )
  );
  check(
      string,
      "unknown id already written",
      Util.Id.to_string(id),
      Util.Id.to_string(TutorialsMode.StoreTutorialKey.load()),
  );

};

let cut_link = () => {
  let opened =
    Test_ExportAll.follow_share(
      ~edit_share=value => String.drop_suffix(value, 1),
      Test_ExportAll.selected_pad("12"),
      {
        current: 0,
        scratchpads: [],
      },
    );
  check(
    string,
    "shortened program",
    "1",
    Test_SaveLeft.Law.slide_text(
      List.nth_exn(opened.scratchpads, opened.current),
    ),
  );
};

/* Each row pins the observed failure. A repair should replace the row
   with a check of what the user can still open. */
let row = (~speed=`Quick, name, f) =>
  test_case("Known fault: " ++ name, speed, TestStore.with_clean_store(f));
let index = (i, n) =>
  Invalid_argument(
    Printf.sprintf("List.nth_exn %d called on list of length %d", i, n),
  );

let tests = (
  "Slide recovery",
  [
    row("#3936 a truncated slide blocks load", () =>
      check_raises("load", incomplete, bad_slide)
    ),
    row("#3936 a truncated slide blocks export", () =>
      check_raises("export", incomplete, bad_export)
    ),
    row("#3937 invalid current blocks the only slide", () =>
      check_raises("current", index(1, 1), bad_index)
    ),
    row(~speed=`Slow, "#3938 an empty configuration roster raises", () =>
      check_raises("configuration", index(0, 0), () =>
        ignore(ConfigurationMode.Model.unpersist(~settings, (0, [])))
      )
    ),
    row("#3668 a cut share link opens a different program", cut_link),
    row("#3935 a damaged tutorial aborts import", damaged_import),
    row("#3940 a retired lesson aborts import", retired_lesson),
  ],
);
