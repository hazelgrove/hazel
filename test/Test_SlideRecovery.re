open Alcotest;
open Web;
module P = ScratchMode.Persist;

let settings = Language.CoreSettings.on;
let update = action =>
  ScratchMode.Update.update(
    ~settings=Settings.Model.init,
    ~is_documentation=true,
    ~schedule_action=_ => (),
    action,
    {
      current: 0,
      scratchpads: [ScratchMode.Scratchpad.blank_code("A")],
    },
  ).
    model;

let cancel = f => {
  Js_of_ocaml.(
    FakePage.with_props(
      FakePage.window,
      [
        ("prompt", Js.Unsafe.inject(Js.wrap_callback((_, _) => Js.null))),
        ("confirm", Js.Unsafe.inject(Js.wrap_callback(_ => Js._true))),
      ],
      f,
    )
  );
};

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

let old_edit = () => {
  let name = List.hd_exn(snd(Editors.Store.doc_defaults()));
  let file = P.export_all("doc", ~default_names=[name], ~default_current=0);
  TestStore.save_code_slide("doc", name, "1");
  P.import_all("doc", file);
  let restored = P.load_scratchpad(~settings, "doc", name);
  check(
    string,
    "stale local edit",
    "1",
    Test_SaveLeft.Law.slide_text(restored),
  );
};

let cancelled_add = () => {
  P.save_meta(
    "doc",
    {
      current: 0,
      names: ["A"],
    },
  );
  TestStore.save_code_slide("doc", "A", "1");
  let start = Test_SaveLeft.open_in(Documentation);
  let edited =
    Test_SaveLeft.run_all(start, [Test_SaveLeft.paste, Test_SaveLeft.undo]);
  check(int, "setup", 1, Test_Undo.redo_len(edited));
  let after =
    cancel(() => Test_SaveLeft.run(edited, Editors(Scratch(AddSlide))));
  check(int, "redo lost", 0, Test_Undo.redo_len(after));
  check(int, "spurious undo", 1, Test_Undo.undo_len(after));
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
  switch (
    TutorialsMode.Store.import(
      ~settings,
      data,
      ~tutorial_lessons=TutorialSettings.lessons,
      ~instructor_mode=false,
    )
  ) {
  | exception (Sexplib0.Sexp.Not_found_s(_)) =>
    check(
      string,
      "unknown id already written",
      Util.Id.to_string(id),
      Util.Id.to_string(TutorialsMode.StoreTutorialKey.load()),
    )
  | () => fail("lesson import recovered, check the remaining lessons")
  };
};

let cut_link = () => {
  let pad =
    ScratchMode.Scratchpad.mk_code(
      ~name="A",
      ~editor=
        CellEditor.Model.mk(
          Haz3lcore.Editor.Model.mk(
            Test_ProjectorEdits.parse("12"),
            ~root=Exp,
          ),
        ),
      (),
    );
  let args =
    ScratchMode.Update.share_params(pad)
    |> List.filter_map(~f=((k, v)) =>
         Option.map(v, ~f=v =>
           (k, String.equal(k, "share") ? String.drop_suffix(v, 1) : v)
         )
       )
    |> Js_of_ocaml.Url.encode_arguments;
  let opened =
    Test_ExportAll.with_query(args, () =>
      ScratchMode.integrate_share(
        ~settings,
        {
          current: 0,
          scratchpads: [],
        },
      )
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
    row("a truncated slide blocks load", () =>
      check_raises("load", incomplete, bad_slide)
    ),
    row("a truncated slide blocks export", () =>
      check_raises("export", incomplete, bad_export)
    ),
    row("invalid current blocks the only slide", () =>
      check_raises("current", index(1, 1), bad_index)
    ),
    row(~speed=`Slow, "an empty configuration roster raises", () =>
      check_raises("configuration", index(0, 0), () =>
        ignore(ConfigurationMode.Model.unpersist(~settings, (0, [])))
      )
    ),
    row("#3879 importing a truncated slide raises", () =>
      check_raises("slide", incomplete, () =>
        ignore(update(FinishImportScratchpad(Some("("))))
      )
    ),
    row(
      "#3880 cancelling after deleting the last slide leaves no current slide",
      () => {
      let after = cancel(() => update(DeleteSlide));
      check_raises("hydrate", index(0, 0), () =>
        ignore(P.hydrate_current(~settings, "doc", after))
      );
    }),
    row("#3881 cancelling Add Slide loses redo", cancelled_add),
    row("#3882 importing an untouched slide keeps a local edit", old_edit),
    row("#3668 a cut share link opens a different program", cut_link),
    row("a damaged tutorial aborts import", damaged_import),
    row("a retired lesson aborts import", retired_lesson),
  ],
);
