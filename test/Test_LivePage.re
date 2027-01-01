open Alcotest;
open Web;

/* What only the open page knows (Globals.Live) outlives whatever replaces the
   page's state: undo and redo, imports, and recovery from a crash. */

let wrap = (page: Page.Model.t): CrashHandling.Model.t => {
  model: {
    current: {
      current: page,
      undo_stack: [],
      redo_stack: [],
    },
    future_log: [],
    past_log: [],
    replay_messages: [],
    replay_toggle: false,
  },
};
let page_of = (m: CrashHandling.Model.t): Page.Model.t =>
  m.model.current.current;
let live_of = (m: CrashHandling.Model.t): Globals.Live.t =>
  page_of(m).globals.live;

let update =
    (action: Page.Update.t, m: CrashHandling.Model.t): CrashHandling.Model.t =>
  CrashHandling.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    m,
  ).
    model;

[@deriving show({ with_path: false })]
type step =
  | Act(Page.Update.t)
  /* the page's view reports the rows only while they are tracked */
  | Scroll(Globals.VisibleRows.t)
  | OtherSlide
  | EnlargeWindow
  /* Import All, of settings with this auto-probe mode */
  | Import(Haz3lcore.AutoProbe.t)
  | ImportLog
  /* the view is drawn without a crash, which makes it the last good state */
  | Draw
  /* the crash screen, during which Cmd is released, left by this action */
  | CrashScreen(Page.Update.t);

/* Before each step that may replace the page's state, the page reports
   something, so that the state replaced and the new one differ in it. Importing
   a log builds every lesson and exercise anew, about a second each time. */
let gen_steps = (~log_imports: bool): QCheck.Gen.t(list(step)) => {
  open QCheck.Gen;
  let globals = (a: Globals.Update.t): step => Act(Globals(a));
  let gen_report =
    oneof_weighted([
      (
        1,
        map(
          size =>
            globals(
              SetFontMetrics({
                row_height: size *. 2.,
                col_width: size,
              }),
            ),
          oneof_list([9., 12.]),
        ),
      ),
      (1, map(down => globals(SetMetaDown(down)), bool)),
      (
        1,
        map(
          filter => globals(SetSettingsFilter(filter)),
          oneof_list(["", "probe"]),
        ),
      ),
      (
        3,
        map(
          (first): step =>
            Scroll({
              first,
              last: first + 40,
            }),
          int_range(0, 50),
        ),
      ),
    ]);
  let gen_autoprobe =
    oneof_weighted([
      (3, return(Haz3lcore.AutoProbe.All)),
      (1, return(Haz3lcore.AutoProbe.Off)),
    ]);
  let gen_other =
    oneof_weighted([
      (2, return(globals(ActiveEditor(Insert("1"))))),
      (4, return(OtherSlide)),
      (2, return(EnlargeWindow)),
      (6, return(globals(Undo))),
      (3, return(globals(Redo))),
      (5, map(mode => globals(Set(SetAutoprobe(mode))), gen_autoprobe)),
      (
        4,
        map(
          (mode): step => Act(Editors(SwitchMode(mode))),
          oneof_list([EditorMode.Scratch, Documentation, Tutorial]),
        ),
      ),
      (2, map(mode => Import(mode), gen_autoprobe)),
      (log_imports ? 1 : 0, return(ImportLog)),
      (2, return(Draw)),
      (
        4,
        map(
          (leave: Globals.Update.t) => CrashScreen(Globals(leave)),
          oneof_list([
            Globals.Update.ClearException,
            Globals.Update.RestoreLastKnownGood,
          ]),
        ),
      ),
    ]);
  map(
    List.concat,
    list_size(
      int_range(1, 20),
      map2((report, other) => [report, other], gen_report, gen_other),
    ),
  );
};

let empty_slide =
  lazy(
    ScratchMode.Persist.export_all(
      "scratch",
      ~default_names=["empty"],
      ~default_current=0,
    )
  );

/* A small saved state, with an empty slide each in Scratch and Documentation.
   Export.mk_all would put in every lesson and exercise, which an import then
   builds. */
let small_export = (mode: Haz3lcore.AutoProbe.t): Export.all => {
  HazelDB.kv_clear();
  Settings.Store.save({
    ...Settings.Model.init,
    autoprobe_mode: mode,
  });
  let all: Export.all = {
    format: Haz3lcore.PersistentZipper.current_format,
    settings: Settings.Store.export(),
    explainThisModel: ExplainThisModel.Store.export(),
    scratch: Lazy.force(empty_slide),
    documentation: Lazy.force(empty_slide),
    configuration: "",
    exercise:
      {
        ExercisesMode.Model.cur_exercise:
          ExercisesMode.StoreExerciseKey.load(),
        exercise_data: [],
      }
      |> ExercisesMode.Store.write_export,
    tutorial:
      {
        TutorialsMode.Model.cur_exercise:
          TutorialsMode.StoreTutorialKey.load(),
        exercise_data: [],
      }
      |> TutorialsMode.Store.sexp_of_exercise_export
      |> Sexplib.Sexp.to_string,
    log: "()",
  };
  HazelDB.kv_clear();
  all;
};
let export = mode =>
  small_export(mode) |> Export.to_json |> Yojson.Safe.to_string;
let export_off = lazy(export(Off));
let export_all = lazy(export(All));
let export_of = (mode: Haz3lcore.AutoProbe.t): string =>
  Lazy.force(
    switch (mode) {
    | Off => export_off
    | _ => export_all
    },
  );

/* Forces the exports too, as making one clears the store. */
let start =
  lazy({
    let _: list(string) =
      List.map([Haz3lcore.AutoProbe.Off, All], ~f=export_of);
    wrap(Page.Store.load()) |> update(Globals(Set(SetAutoprobe(All))));
  });

/* Exercise the same actions while the range is kept for waiting code alone. */
let waiting_start = lazy(wrap(snd(Test_PendingCode.scratch_pages())));

let tracks = (m: CrashHandling.Model.t) => {
  let page = page_of(m);
  Editors.Model.tracks_visible_rows(
    ~settings=page.globals.settings,
    page.editors,
  );
};

let calculate =
  CrashHandling.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited=false,
    ~dynamics=false,
  );

/* Which of the two slides of waiting_start is shown */
let slide = (m: CrashHandling.Model.t): option(int) =>
  switch (page_of(m).editors) {
  | Scratch({ current, scratchpads: [_, _] }) => Some(current)
  | Scratch(_)
  | Documentation(_)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => None
  };

let run = (step: step, m: CrashHandling.Model.t): CrashHandling.Model.t =>
  switch (step) {
  /* A change of setting takes effect on the range in calculate. */
  | Act(Globals(Set(_)) as action) => calculate(m, update(action, m))
  | Act(action) => update(action, m)
  | OtherSlide =>
    switch (slide(m)) {
    | Some(current) =>
      update(Editors(Scratch(SwitchSlide(1 - current))), m)
    | None => m
    }
  | EnlargeWindow => m
  | Scroll(rows) =>
    tracks(m) ? update(Globals(UpdateVisibleRows(Some(rows))), m) : m
  | Import(mode) =>
    update(Globals(FinishImportAll(Some(export_of(mode)))), m)
  | ImportLog =>
    update(Globals(Log(FinishImport(Some(export_of(Off))))), m)
  | Draw =>
    CrashHandling.last_known_good := Some(m.model);
    m;
  | CrashScreen(leave) =>
    CrashHandling.current_exception := Some(View("boom"));
    m |> update(Globals(SetMetaDown(false))) |> update(leave);
  };

/* What the page has last reported. Rows hold for the text and the editor they
   were measured in, and go stale once untracked. */
let expected =
    (
      step: step,
      ~before: CrashHandling.Model.t,
      ~after: CrashHandling.Model.t,
      ~drawn: Globals.Live.t,
    )
    : Globals.Live.t => {
  let live = live_of(before);
  let key = m => Editors.Model.editor_key(page_of(m).editors);
  let tracked = tracks(after);
  let live =
    switch (step) {
    | Act(Globals(SetFontMetrics(font_metrics))) => {
        ...live,
        font_metrics,
      }
    | Act(Globals(SetMetaDown(meta_down))) => {
        ...live,
        meta_down,
      }
    | Act(Globals(SetSettingsFilter(settings_filter))) => {
        ...live,
        settings_filter,
      }
    | Scroll(rows) => {
        ...live,
        visible_rows: Some(rows),
      }
    | Import(_)
    | ImportLog => {
        ...live,
        visible_rows: None,
      }
    | CrashScreen(_) => {
        ...live,
        meta_down: false,
      }
    | Act(_)
    | OtherSlide
    | EnlargeWindow
    | Draw => live
    };
  switch (step) {
  /* the rows that were drawn without a crash */
  | CrashScreen(Globals(RestoreLastKnownGood)) => {
      ...live,
      visible_rows: drawn.visible_rows,
    }
  | _ when tracked && String.equal(key(before), key(after)) => live
  | _ => {
      ...live,
      visible_rows: None,
    }
  };
};

/* The view still shows the outgoing slide during calculate. Once the new
   layout is on screen, its visible text must be drawn even if it all fits. */
let follow = (step, before, after) => {
  let height = m =>
    switch (slide(m)) {
    | Some(0) => 200
    | Some(_)
    | None => 10
    };
  Test_PendingCode.with_screen(set => {
    let show = (m, ~window, ~top) => {
      let px = int_of_float(live_of(m).font_metrics.row_height);
      set("scrollHeight", max(window, height(m)) * px);
      set("clientHeight", window * px);
      set("scrolled", top * px);
    };
    let top =
      switch (live_of(before).visible_rows) {
      | Some(rows) when height(before) > 30 => rows.first
      | Some(_)
      | None => 0
      };
    show(before, ~window=30, ~top);
    let calculated = calculate(before, after);
    let window =
      switch (step) {
      | EnlargeWindow => 250
      | Act(_)
      | Scroll(_)
      | OtherSlide
      | Import(_)
      | ImportLog
      | Draw
      | CrashScreen(_) => 30
      };
    show(calculated, ~window, ~top=0);
    let followed =
      switch (Page.View.follow_rows(page_of(calculated))) {
      | None => calculated
      | Some(action) => calculate(calculated, update(action, calculated))
      };
    let last = min(window, height(calculated)) - 1;
    switch (live_of(followed).visible_rows) {
    | Some(rows) when rows.first > 0 || rows.last < last =>
      QCheck.Test.fail_reportf(
        "after %s, rows %d..%d hide part of 0..%d",
        show_step(step),
        rows.first,
        rows.last,
        last,
      )
    | Some(_)
    | None => followed
    };
  });
};

let live_state_outlives_the_page = {
  let cases = (~log_imports) =>
    QCheck.make(
      ~print=QCheck.Print.(pair(bool, list(show_step))),
      ~shrink=QCheck.Shrink.(pair(nil, list)),
      QCheck.Gen.(pair(bool, gen_steps(~log_imports))),
    );
  QuickAndSlow.law(
    ~quick=20,
    ~count=100,
    "the live page's state is what the page last reported, whatever replaces the rest",
    /* The quick test of a log import is in Test_SidebarDefaults. */
    ~slow_cases=cases(~log_imports=true),
    cases(~log_imports=false),
    ((waiting, steps)) => {
      let tutorial = Lazy.force(start);
      let start = waiting ? Lazy.force(waiting_start) : tutorial;
      HazelDB.kv_clear();
      Lazy.force(empty_slide)
      |> Sexplib.Sexp.of_string
      |> ScratchMode.Model.persistent_of_sexp
      |> ScratchMode.Persist.import_all("doc");
      CrashHandling.last_known_good := Some(start.model);
      let check_step = ((before, drawn), step) => {
        let after = run(step, before);
        let expected = expected(step, ~before, ~after, ~drawn);
        if (!Globals.Live.equal(expected, live_of(after))) {
          QCheck.Test.fail_reportf(
            "after %s:\nexpected %s\ngot %s",
            show_step(step),
            Globals.Live.show(expected),
            Globals.Live.show(live_of(after)),
          );
        };
        let after =
          switch (step) {
          | OtherSlide
          | EnlargeWindow
          | Act(Globals(Undo | Redo)) when Option.is_some(slide(after)) =>
            follow(step, before, after)
          | OtherSlide
          | EnlargeWindow
          | Act(_)
          | Scroll(_)
          | Import(_)
          | ImportLog
          | Draw
          | CrashScreen(_) => after
          };
        (
          after,
          switch (step) {
          | Draw => live_of(after)
          | _ => drawn
          },
        );
      };
      Exn.protect(
        ~f=
          () => {
            let _ =
              List.fold(
                steps,
                ~init=(start, live_of(start)),
                ~f=check_step,
              );
            true;
          },
        ~finally=
          () => {
            CrashHandling.last_known_good := None;
            CrashHandling.current_exception := None;
            HazelDB.kv_clear();
          },
      );
    },
  );
};

/* A crash in calculate goes back to the model from before the action, keeping
   what the action changed of the live state. */
let calculate_crash_keeps_live_state = () => {
  HazelDB.kv_clear();
  let previous =
    wrap(Page.Store.load()) |> update(Globals(Set(SetAutoprobe(All))));
  let live: Globals.Live.t = {
    font_metrics: {
      row_height: 24.5,
      col_width: 9.6,
    },
    meta_down: true,
    visible_rows:
      Some({
        first: 10,
        last: 50,
      }),
    settings_filter: "probe",
  };
  let page = page_of(previous) |> Page.Model.with_live(live);
  /* No tutorial has this index, so calculating it raises. */
  let crashing = {
    ...page,
    editors:
      switch (page.editors) {
      | Tutorial(m) =>
        Editors.Model.Tutorial({
          ...m,
          current: List.length(m.exercises),
        })
      | Scratch(_)
      | Documentation(_)
      | Exercises(_)
      | Config(_) => fail("expected the default mode to be Tutorial")
      },
  };
  let recovered =
    CrashHandling.Update.calculate(
      ~schedule_action=_ => (),
      ~is_edited=true,
      ~dynamics=false,
      previous,
      wrap(crashing),
    );
  let crashed =
    switch (CrashHandling.current_exception^) {
    | Some(Calculate(_)) => true
    | Some(Update(_) | View(_))
    | None => false
    };
  CrashHandling.current_exception := None;
  check(bool, "calculate crashed", true, crashed);
  check(
    string,
    "went back to the previous editor",
    Editors.Model.editor_key(page.editors),
    Editors.Model.editor_key(page_of(recovered).editors),
  );
  /* The crashing editor is another one, so its rows are not kept. */
  check(
    testable(Globals.Live.pp, Globals.Live.equal),
    "the live state",
    {
      ...live,
      visible_rows: None,
    },
    live_of(recovered),
  );
};

/* No code is on the screen here, so the page asks to forget its rows. The crash
   screen drops that, and would be asked again at each frame. */
let crash_screen_follows_no_rows = () => {
  let page = page_of(Lazy.force(waiting_start));
  let m =
    page
    |> Page.Model.with_live({
         ...page.globals.live,
         visible_rows:
           Some({
             first: 0,
             last: 40,
           }),
       })
    |> wrap;
  let asks = () => Option.is_some(CrashHandling.View.follow_rows(m));
  check(bool, "the page asks", true, asks());
  CrashHandling.current_exception := Some(View("a crash"));
  let crashed = asks();
  CrashHandling.current_exception := None;
  check(bool, "the crash screen does not", false, crashed);
};

/* Main, which can't be linked here as it starts the page, sends this action
   from this listener. */
let window_blur_releases_cmd = () => {
  module Js = Js_of_ocaml.Js;
  let page =
    ref(
      wrap(OneLessonPage.first()) |> update(Globals(SetMetaDown(true))),
    );
  let listeners = ref([]);
  let listen =
    Js.wrap_callback((event, handler: Js.Unsafe.any, options) => {
      let capture =
        Js.to_bool(Js.Unsafe.get(options, Js.string("capture")));
      listeners := [(Js.to_string(event), capture, handler), ...listeners^];
    });
  FakePage.with_props(
    FakePage.window, [("addEventListener", Js.Unsafe.inject(listen))], () =>
    Util.JsUtil.on_window_blur(() =>
      page := update(Globals(SetMetaDown(false)), page^)
    )
  );
  let held = () => live_of(page^).meta_down;
  check(bool, "Cmd is held", true, held());
  switch (listeners^) {
  /* Capturing would also hear each element on the page lose focus. */
  | [("blur", false, handler)] =>
    ignore(
      Js.Unsafe.fun_call(
        handler,
        [|Js.Unsafe.inject(Js.Unsafe.obj([||]))|],
      ),
    )
  | _ => fail("expected one listener on the window, for its own blur")
  };
  check(bool, "Cmd is held after the window's blur", false, held());
};

let exercise_with_editor = saved => {
  let id = ExercisesMode.StoreExerciseKey.load();
  let entry =
    ExercisesMode.Model.PCode({
      editors: [(YourImpl, saved)],
      title: None,
      hidden_bugs: None,
      prompt: None,
      point_distribution: None,
      required: None,
      module_name: None,
      syntax_tests: None,
      hidden_test_hints: None,
    });
  ExercisesMode.Store.write_export({
    cur_exercise: id,
    exercise_data: [(id, entry)],
  });
};

/* A rejected file must leave the editor and its history available. */
let rejected_imports = () => {
  let m = Lazy.force(waiting_start);
  let rejected = (label, action) => {
    module Js = Js_of_ocaml.Js;
    let messages = ref([]);
    let alert =
      Js.wrap_callback(message =>
        messages := [Js.to_string(message), ...messages^]
      );
    let after =
      FakePage.with_props(
        FakePage.window, [("alert", Js.Unsafe.inject(alert))], () =>
        update(action, m)
      );
    let crashed = Option.is_some(CrashHandling.current_exception^);
    if (crashed) {
      ignore(update(Globals(ClearException), m));
    };
    check(bool, label ++ " did not crash", false, crashed);
    check(
      list(string),
      label ++ " explained the refusal",
      [ExportFormat.message],
      messages^,
    );
    check(
      bool,
      label ++ " kept the page and history",
      true,
      phys_equal(m, after),
    );
  };
  let current = small_export(Off);
  let saved = {
    ...current,
    format: 1,
  };
  let file = saved |> Export.to_json |> Yojson.Safe.to_string;
  let unsupported = {
    ...Haz3lcore.PersistentZipper.of_text("1"),
    format: 1,
  };
  let editor =
    CellEditor.Model.from_persistent_zipper(~root=Exp, unsupported);
  let scratch =
    editor |> CellEditor.Model.sexp_of_persistent |> Sexplib.Sexp.to_string;
  rejected("submission", Globals(FinishImportAll(Some(file))));
  rejected("log", Globals(Log(FinishImport(Some(file)))));
  rejected(
    "scratchpad",
    Editors(Scratch(FinishImportScratchpad(Some(scratch)))),
  );
  /* The outer format can be current even when one editor is not. A late
     rejection would already have overwritten the stored scratchpads. */
  Page.Store.save(page_of(m));
  let slides = () => HazelDB.kv_get(ScratchMode.Persist.meta_key("scratch"));
  let before = slides();
  let nested = (label, submission) => {
    let data = submission |> Export.to_json |> Yojson.Safe.to_string;
    rejected(label, Globals(FinishImportAll(Some(data))));
    check(
      option(string),
      label ++ " kept the saved slides",
      before,
      slides(),
    );
  };
  let exercise = exercise_with_editor(unsupported);
  nested(
    "exercise editor",
    {
      ...current,
      exercise,
    },
  );
  let lesson = List.hd_exn(TutorialSettings.lessons);
  let tutorial =
    {
      TutorialsMode.Model.cur_exercise: lesson.id,
      exercise_data: [(lesson.id, [(Tutorial.YourImpl, unsupported)])],
    }
    |> TutorialsMode.Store.sexp_of_exercise_export
    |> Sexplib.Sexp.to_string;
  nested(
    "tutorial editor",
    {
      ...current,
      tutorial,
    },
  );
  let collection =
    ScratchMode.Persist.export_all(
      "scratch",
      ~default_names=[],
      ~default_current=0,
    )
    |> String.substr_replace_first(
         ~pattern=
           Printf.sprintf(
             "(format %d)",
             Haz3lcore.PersistentZipper.current_format,
           ),
         ~with_="(format 1)",
       );
  check(
    bool,
    "scratch includes an incompatible editor",
    true,
    String.is_substring(collection, ~substring="(format 1)"),
  );
  nested(
    "scratch editor",
    {
      ...current,
      scratch: collection,
    },
  );
  nested(
    "documentation editor",
    {
      ...current,
      documentation: collection,
    },
  );
  let configuration =
    ConfigurationMode.StoreConfig.serialize((
      0,
      [(ConfigurationMode.Model.persistence_key(Shortcuts), Some(editor))],
    ));
  nested(
    "configuration editor",
    {
      ...current,
      configuration,
    },
  );
};

let tests = (
  "LivePage",
  [
    test_case(
      "unsupported imports keep the editor usable",
      `Quick,
      rejected_imports,
    ),
    test_case(
      "a crash in calculate keeps the live page's state",
      `Quick,
      calculate_crash_keeps_live_state,
    ),
    test_case(
      "the crash screen follows no rows",
      `Quick,
      crash_screen_follows_no_rows,
    ),
    test_case(
      "the window losing focus releases Cmd",
      `Quick,
      window_blur_releases_cmd,
    ),
  ]
  @ live_state_outlives_the_page,
);
