open Alcotest;
open Web;

/* Export All / Import All must carry every slide the app shows: the
   Configuration slides, and the Documentation derivation slides even when
   Documentation mode has never been opened (no slide meta stored yet). */

let settings = Language.CoreSettings.on;

let export = () =>
  Export.mk_all(~core_settings=settings, ~instructor_mode=false, ~log="");

/* Building a lesson from its source is what takes the time of an export, of an
   import and of loading Tutorial, which do it for each lesson. An export builds
   none that is saved, so this saves all [but] some, with no programs... */
let leave_out_lessons = (~but=[], ()) =>
  List.iter(TutorialSettings.lessons, ~f=lesson =>
    if (!List.mem(but, lesson.id, ~equal=Haz3lcore.Id.equal)) {
      HazelDB.kv_save(
        Store.key_to_string(Tutorial(lesson.id)),
        Sexplib.Sexp.to_string(TutorialMode.Model.sexp_of_persistent([])),
      );
    }
  );

let exported_lessons = (all: Export.all): TutorialsMode.Store.exercise_export =>
  all.tutorial
  |> Sexplib.Sexp.of_string
  |> TutorialsMode.Store.exercise_export_of_sexp;

/* ... and this imports only what has programs. */
let import = (all: Export.all) => {
  let lessons = exported_lessons(all);
  let all = {
    ...all,
    tutorial:
      {
        ...lessons,
        exercise_data:
          List.filter(lessons.exercise_data, ~f=((_, programs)) =>
            !List.is_empty(programs)
          ),
      }
      |> TutorialsMode.Store.sexp_of_exercise_export
      |> Sexplib.Sexp.to_string,
  };
  Export.import_all(
    ~import_log=_ => (),
    all |> Export.to_json |> Yojson.Safe.to_string,
    ~exercise_specs=ExerciseSettings.exercises(),
    ~tutorial_lessons=TutorialSettings.lessons,
  );
};

let doc_names = (documentation: string): list(string) => {
  let (_, slides) =
    documentation
    |> Sexplib.Sexp.of_string
    |> ScratchMode.Model.persistent_of_sexp;
  List.map(~f=(sp: ScratchMode.Scratchpad.persistent) => sp.name, slides);
};

let derivation_doc_slides_exported = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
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
  leave_out_lessons();
  let all = export();
  HazelDB.kv_clear();
  import(all);
  /* Read the imported names directly: loading the current (code) slide
     builds an editor we throw away. Missing metadata must fail the test
     instead of silently supplying the default names. */
  let meta = ScratchMode.Persist.load_meta("doc") |> Option.value_exn;
  let names = Init.documentation_drv_slide_names();
  List.iter(names, ~f=drv =>
    check(
      bool,
      drv ++ " is imported",
      true,
      List.mem(meta.names, drv, ~equal=String.equal),
    )
  );
  if (!QuickAndSlow.is_quick_run) {
    let doc = Editors.Store.load_documentation(~settings);
    let opened =
      List.map(doc.scratchpads, ~f=(s: ScratchMode.Scratchpad.t) => s.name);
    List.iter(names, ~f=name =>
      check(
        bool,
        name ++ " is listed",
        true,
        List.mem(opened, name, ~equal=String.equal),
      )
    );
  };
  /* An untouched slide has no stored kind. Open one from its imported
     name to check that it comes back as a derivation, all five in full. */
  List.iter(
    QuickAndSlow.is_quick_run ? List.take(names, 1) : names,
    ~f=drv => {
      let slide = ScratchMode.Persist.load_scratchpad(~settings, "doc", drv);
      check(string, "imported name", drv, slide.name);
      switch (slide.kind) {
      | Drv(_) => ()
      | Code(_) => fail(drv ++ " became a code slide")
      };
    },
  );
};

/* The program that Tutorial shows for a lesson, which is made of what
   TutorialsMode loads from the store. */
let lesson_code = (lesson: TutorialText.lesson): string => {
  let programs =
    List.Assoc.find_exn(
      TutorialsMode.Store.load().exercise_data,
      lesson.id,
      ~equal=Haz3lcore.Id.equal,
    );
  let model =
    TutorialMode.Model.unpersist(
      ~settings,
      ~instructor_mode=false,
      programs,
      Lazy.force(lesson.spec),
    );
  Haz3lcore.MarkerParse.to_text(model.editors.your_impl.state.zipper);
};

/* Tutorial mode is never entered before the export, so the store alone
   carries the work, and untouched lessons come from their sources: [every]
   other lesson, or one. */
let tutorial_work_round_trips = (~every, ()) => {
  HazelDB.kv_clear();
  let work = "let saved_work = 1 in saved_work";
  let lesson = List.nth_exn(TutorialSettings.lessons, 1);
  let untouched = List.nth_exn(TutorialSettings.lessons, 2);
  if (!every) {
    leave_out_lessons(~but=[lesson.id, untouched.id], ());
  };
  TutorialMode.Model.unpersist(
    ~settings,
    ~instructor_mode=false,
    [(Tutorial.YourImpl, Haz3lcore.PersistentZipper.of_text(work))],
    Lazy.force(lesson.spec),
  )
  |> TutorialsMode.Store.save_exercise;
  TutorialsMode.StoreTutorialKey.save(lesson.id);
  let all = export();
  check(
    int,
    "lessons exported with their programs",
    every ? List.length(TutorialSettings.lessons) : 2,
    List.count(exported_lessons(all).exercise_data, ~f=((_, programs)) =>
      !List.is_empty(programs)
    ),
  );
  HazelDB.kv_clear();
  import(all);
  check(
    string,
    "the current lesson",
    Haz3lcore.Id.to_string(lesson.id),
    Haz3lcore.Id.to_string(TutorialsMode.Store.load().cur_exercise),
  );
  check(string, "the saved work", work, lesson_code(lesson));
  check(
    string,
    "an untouched lesson's own program",
    Haz3lcore.MarkerParse.to_text(Lazy.force(untouched.spec).your_impl),
    lesson_code(untouched),
  );
};

/* Saved hidden tests stay in the store in either mode, but only an
   instructor's export holds them. */
let hidden_tests_are_exported_to_instructors_only = () => {
  HazelDB.kv_clear();
  let lesson = List.nth_exn(TutorialSettings.lessons, 1);
  leave_out_lessons(~but=[lesson.id], ());
  TutorialMode.Model.unpersist(
    ~settings,
    ~instructor_mode=true,
    [
      (
        Tutorial.HiddenTests,
        Haz3lcore.PersistentZipper.of_text("test 1 == 1 end"),
      ),
    ],
    Lazy.force(lesson.spec),
  )
  |> TutorialsMode.Store.save_exercise;
  let lessons_with_tests = (~instructor_mode) =>
    TutorialsMode.Store.export(~settings, ~instructor_mode)
    |> Sexplib.Sexp.of_string
    |> TutorialsMode.Store.exercise_export_of_sexp
    |> (data => data.exercise_data)
    |> List.filter_map(~f=((id, programs)) =>
         List.exists(programs, ~f=((pos, _)) =>
           switch (pos) {
           | Tutorial.HiddenTests => true
           | YourImpl => false
           }
         )
           ? Some(Haz3lcore.Id.to_string(id)) : None
       );
  check(
    list(string),
    "a student's export",
    [],
    lessons_with_tests(~instructor_mode=false),
  );
  check(
    list(string),
    "an instructor's export",
    [Haz3lcore.Id.to_string(lesson.id)],
    lessons_with_tests(~instructor_mode=true),
  );
  HazelDB.kv_clear();
};

module CM = ConfigurationMode;

/* The keys of the slides stored as edited (Some(..)); an untouched slide is
   stored as None, the "follow the built-in default" sentinel. */
let edited_slides = ((_, slides): CM.Model.persistent): list(string) =>
  List.filter_map(
    ~f=((key, slide)) => Option.is_some(slide) ? Some(key) : None,
    slides,
  );

/* A real edit to the Shortcuts slide, made current, normalized through
   persist the way the store holds it: Shortcuts Some(..), Colors None. */
let edited_config = (): CM.Model.persistent => {
  /* A short program of the slide's kind of text: the whole built-in slide
     takes seconds to parse, and what is exported is the stored text. */
  let edited = "# my shortcuts \nlet my_shortcuts =\n  ^^probe(1)\nin my_shortcuts";
  let stored = (
    1,
    [
      (CM.Model.persistence_key(ColorScheme), None),
      (
        CM.Model.persistence_key(Shortcuts),
        Some(
          CellEditor.Model.from_persistent_zipper(
            ~root=Exp,
            Haz3lcore.PersistentZipper.of_slide_text(edited),
          ),
        ),
      ),
    ],
  );
  /* Import and export work on persistent data. Only the full run also
     opens both editors, including the large default Colors slide. */
  QuickAndSlow.is_quick_run
    ? stored : CM.Model.persist(CM.Model.unpersist(~settings, stored));
};

let configuration_round_trips = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
  let edited = edited_config();
  check(
    list(string),
    "only the edited slide is stored",
    [CM.Model.persistence_key(Shortcuts)],
    edited_slides(edited),
  );
  CM.StoreConfig.save(edited);
  let all = export();
  HazelDB.kv_clear();
  import(all);
  check(
    string,
    "configuration survives export + import",
    CM.StoreConfig.serialize(edited),
    HazelDB.kv_get(CM.StoreConfig.key_string) |> Option.value_exn,
  );
};

/* A never-visited Configuration must not come back from a round trip as
   edited slides: that would pin the built-in Colors and Shortcuts as of the
   export, so later default changes would never reach this user. */
let untouched_configuration_stays_untouched = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
  let all = export();
  HazelDB.kv_clear();
  import(all);
  check(
    list(string),
    "no slide is stored as edited",
    [],
    edited_slides(CM.StoreConfig.load()),
  );
};

/* The store can still hold unreadable data after the page has loaded defaults. */
let export_uses_loaded_configuration = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
  HazelDB.kv_save(CM.StoreConfig.key_string, "damaged");
  check(
    string,
    "the new submission contains the configuration in use",
    CM.StoreConfig.serialize(CM.StoreConfig.default()),
    export().configuration,
  );
};

/* Both import buttons check the envelope before reading any mode. */
let reject_old_exports = () => {
  let all = {
    ...Test_LivePage.small_export(Off),
    log: "present",
  };
  let read = json => Export.import_just_log(Yojson.Safe.to_string(json));
  let current = Export.to_json(all);
  check(string, "current", "present", read(current));
  let reject = json =>
    check_raises("incompatible export", ExportFormat.Refused, () =>
      ignore(read(json))
    );
  let fields = Yojson.Safe.Util.to_assoc(current);
  let data = List.Assoc.find_exn(fields, "data", ~equal=String.equal);
  reject(data);
  reject(`Assoc([("format", `Int(0)), ("data", data)]));
  reject(
    ExportFormat.write(
      `Assoc(
        List.Assoc.remove(
          Yojson.Safe.Util.to_assoc(data),
          "configuration",
          ~equal=String.equal,
        ),
      ),
    ),
  );
};

/* Usable backup text does not authorize recovery across a format change. */
let reject_old_editors = () => {
  module P = Haz3lcore.PersistentZipper;
  let saved = P.of_text("1");
  let roundtrip = editor => P.t_of_sexp(P.sexp_of_t(editor));
  check(string, "current editor", "1", roundtrip(saved).backup_text);
  let other = {
    ...saved,
    format: saved.format + 1,
  };
  let rejected = decode =>
    switch (decode(other)) {
    | _ => fail("accepted incompatible editor")
    | exception (P.Unsupported_format(msg)) =>
      check(bool, "diagnostic", true, String.length(msg) > 0)
    };
  rejected(editor => Haz3lcore.PersistentZipper.unpersist(~root=Exp, editor));
  rejected(roundtrip);
  rejected(editor => P.t_of_yojson(P.yojson_of_t(editor)));
};
/* The page save, all store writes and log import must wait for all versions. */
let incompatible_import =
  TestStore.with_clean_store(() => {
    let all = Test_LivePage.small_export(Off);
    let inner =
      Sexplib.Sexp.of_string(all.exercise)
      |> ExportFormat.read_sexp(Fn.id)
      |> Sexplib.Sexp.to_string;
    let old =
      Export.to_json(all)
      |> Yojson.Safe.Util.to_assoc
      |> List.Assoc.find_exn(_, "data", ~equal=String.equal);
    let files = [
      old,
      `Assoc([("format", `Int(0)), ("data", old)]),
      Export.to_json({
        ...all,
        exercise: inner,
      }),
      Export.to_json({
        ...all,
        exercise: "((format 0)(data " ++ inner ++ "))",
      }),
    ];
    let attempts = List.map(files, ~f=file => (file, ExportFormat.Refused));
    let bad_settings = (
      Export.to_json({
        ...all,
        settings: "(",
      }),
      Settings.Store.Unsupported_format(
        "Unsupported settings format. Expected format 2.",
      ),
    );
    List.iter(
      [bad_settings, ...attempts],
      ~f=((file, refusal)) => {
        let called = ref(false);
        let import = () =>
          Export.import_all(
            ~before=() => called := true,
            ~import_log=_ => called := true,
            Yojson.Safe.to_string(file),
            ~exercise_specs=ExerciseSettings.exercises(),
            ~tutorial_lessons=TutorialSettings.lessons,
          );
        check_raises("unreadable import", refusal, import);
        check(bool, "page and log unchanged", false, called^);
        check(
          option(string),
          "settings untouched",
          None,
          HazelDB.kv_get(Store.key_to_string(Settings)),
        );
      },
    );
  });

/* Share sets `name` only together with `share`. A derivation slide has no
   text to share, so it removes both: a previously shared slide's link must
   not survive Share on this one. */
let share_params_need_text = () => {
  HazelDB.kv_clear();
  /* One slide of each kind. */
  let drv_names = Init.documentation_drv_slide_names();
  let (drv_slides, code_slides) =
    Editors.Store.load_documentation(~settings).scratchpads
    |> List.partition_tf(~f=(sp: ScratchMode.Scratchpad.t) =>
         List.mem(drv_names, sp.name, ~equal=String.equal)
       );
  let load = (slides: list(ScratchMode.Scratchpad.t)) =>
    ScratchMode.Persist.load_scratchpad(
      ~settings,
      "doc",
      List.hd_exn(slides).name,
    );
  let is_drv = (sp: ScratchMode.Scratchpad.t) =>
    switch (sp.kind) {
    | Drv(_) => true
    | Code(_) => false
    };
  let drv_slide = load(drv_slides);
  check(bool, "a derivation slide", true, is_drv(drv_slide));
  let drv = ScratchMode.Update.share_params(drv_slide);
  check(
    list(pair(string, option(string))),
    "derivation slide removes both",
    [("name", None), ("share", None)],
    drv,
  );
  let code_slide = load(code_slides);
  check(bool, "a code slide", false, is_drv(code_slide));
  let code = ScratchMode.Update.share_params(code_slide);
  check(
    list(pair(string, bool)),
    "code slide sets both",
    [("name", true), ("share", true)],
    List.map(~f=((k, v)) => (k, Option.is_some(v)), code),
  );
};

let with_query = (query, f) => {
  open Js_of_ocaml;
  let href = Js.string("https://hazel.org/?" ++ query);
  FakePage.with_props(
    Js.Unsafe.get(FakePage.window, "location"),
    [("href", Js.Unsafe.inject(href))],
    f,
  );
};

let follow_share = (pad: ScratchMode.Scratchpad.t, model) => {
  let query =
    ScratchMode.Update.share_params(pad)
    |> List.filter_map(~f=((k, v)) =>
         Option.map(v, ~f=value => (k, value))
       )
    |> Js_of_ocaml.Url.encode_arguments;
  with_query(
    query,
    () => {
      let (name, text) = ScratchMode.read_share() |> Option.value_exn;
      ScratchMode.add_shared(~settings, ~name, ~text, model);
    },
  );
};

module Pad = ScratchMode.Scratchpad;
module Deck = ScratchMode.Model;
module Persist = ScratchMode.Persist;

/* The grammar generator supplies the whole body. Vary the final newlines
   and put a folded value under a probe, which that grammar never draws. */
let prefix = "let a = ^^probe(^^fold(1)) in ";
let programs_of = (arb: QCheck.arbitrary(_)) => {
  let gen = {
    open QCheck.Gen;
    let* (text, choices) = arb.gen;
    let* lines = int_bound(3);
    let+ decorated = bool;
    let body = QCheck_Util.fuzz_whitespace(choices, text);
    let program = decorated ? prefix ++ body : body;
    program ++ String.make(lines, '\n');
  };
  QCheck.make(~print=QCheck.Print.string, gen);
};

let programs = programs_of(Test_MenhirFuzz.arb_fuzzed);
let probed = QuickAndSlow.aim(~minimum=50, "programs with a probe and fold");
let trailing = QuickAndSlow.aim(~minimum=75, "programs ending in a newline");
let aims = [probed, trailing];

let code_pad = (name, z) => {
  let editor = CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(z, ~root=Exp));
  Pad.mk_code(~name, ~editor, ());
};

let code_editor = (pad: Pad.t) => {
  check(bool, "slide open", false, pad.dormant);
  switch (pad.kind) {
  | Code({ editor, _ }) => editor
  | Drv(_) => fail("expected code")
  };
};

let pad_text = pad => CellEditor.Model.to_string(code_editor(pad));
let zipper = pad => code_editor(pad).editor.editor.state.zipper;

let selected_pad = (~name="Mine + 50% & λ", text) => {
  open Haz3lcore;
  let z =
    PersistentZipper.parse_text(~source="slide", ~root=Exp, text ++ "\n")
    |> Option.value_exn;
  let z =
    String.is_prefix(text, ~prefix)
      ? Select.local(ByChar, Right, z) |> Option.value_exn : Select.all(z);
  check(bool, "generated selection", false, Selection.is_empty(z.selection));
  let pad = code_pad(name, z);
  check(string, "generated program", text, pad_text(pad));
  pad;
};

let same_zipper = (label, expected, actual) => {
  Haz3lcore.(
    check(
      testable(Zipper.pp, Zipper.equal),
      label,
      zipper(expected),
      zipper(actual),
    )
  );
};

let current = (deck: Deck.t) => List.nth_exn(deck.scratchpads, deck.current);

let save = (current, scratchpads) => {
  let deck: Deck.t = {
    current,
    scratchpads,
  };
  Persist.save_current(~autosave=false, "scratch", deck);
  deck;
};

let load = () =>
  Persist.load_all(
    "scratch",
    ~settings,
    ~default_names=[],
    ~default_current=0,
  );

let save_pair = pad => {
  /* The neighbour must be distinguishable from a blank placeholder. */
  let other = selected_pad(~name="Other", "2");
  let slides = [pad, other];
  ignore(save(0, slides));
  save(1, slides);
};

/* Reload while the other slide is current. */
let leave_pad = pad => {
  ignore(save_pair(pad));
  let deck = load();
  check(
    bool,
    "shared slide is dormant",
    true,
    List.hd_exn(deck.scratchpads).dormant,
  );
  deck;
};

let check_text = (label, text, z: Haz3lcore.Zipper.t) => {
  check(string, label, text, Haz3lcore.MarkerParse.to_text(z));
  if (String.is_prefix(text, ~prefix)) {
    check(int, "manual probe", 1, List.length(z.refractors.manuals));
    let parsed = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
    check(int, "fold", 1, List.length(parsed.projector_list));
  };
};

/* A new recipient gets the name and all the text, including final newlines. */
let delivered = (pad: Pad.t, text) => {
  let opened =
    follow_share(
      pad,
      {
        current: 0,
        scratchpads: [],
      },
    );
  check(
    list(string),
    "delivered name",
    [pad.name],
    Deck.scratchpad_names(opened),
  );
  check_text("delivered program", text, zipper(current(opened)));
};

/* Reopening a link selects the matching slide without replacing it or copying it. */
let reopened = (~index, pad, deck) => {
  let opened = follow_share(pad, deck);
  check(
    list(string),
    "no copy",
    Deck.scratchpad_names(deck),
    Deck.scratchpad_names(opened),
  );
  check(int, "original position", index, opened.current);
  same_zipper("original zipper", pad, current(opened));
  if (deck.current != index) {
    same_zipper(
      "slide left open",
      current(deck),
      List.nth_exn(opened.scratchpads, deck.current),
    );
  };
};

let with_pad = (f, text) =>
  TestStore.with_clean_store(
    () => {
      let pad = selected_pad(text);
      f(pad, text);
      if (String.is_suffix(text, ~suffix="\n")) {
        QuickAndSlow.reach(trailing);
      };
      if (String.is_prefix(text, ~prefix)) {
        QuickAndSlow.reach(probed);
      };
      true;
    },
    (),
  );

let share_roundtrip =
  QuickAndSlow.law(
    ~slow_cases=programs_of(Test_MenhirFuzz.arb_fuzzed_full()),
    ~aims,
    ~quick=2,
    ~parts=10,
    ~count=200,
    "a share delivers the program and reopens its live or dormant original",
    programs,
    with_pad((pad, text) => {
      delivered(pad, text);
      reopened(
        ~index=0,
        pad,
        {
          current: 0,
          scratchpads: [pad],
        },
      );
      let dormant = leave_pad(pad);
      reopened(
        ~index=1,
        pad,
        {
          current: 0,
          scratchpads: [current(dormant), pad],
        },
      );
      reopened(~index=0, pad, dormant);
    }),
  );

/* Import restores the roster and the entire zipper of each slide, even unopened ones. */
let same_deck = (expected: Deck.t, restored: Deck.t) => {
  check(int, "current slide", expected.current, restored.current);
  check(
    list(string),
    "slide names",
    Deck.scratchpad_names(expected),
    Deck.scratchpad_names(restored),
  );
  List.iteri(
    expected.scratchpads,
    ~f=(i, pad) => {
      let opened =
        Persist.hydrate_current(
          ~settings,
          "scratch",
          {
            ...restored,
            current: i,
          },
        );
      same_zipper("saved zipper of " ++ pad.name, pad, current(opened));
    },
  );
};

/* Damage only the serialized zipper of an imported slide. */
let damage = name =>
  switch (Persist.load_slide_kind("scratch", name)) {
  | Some(CodePersist({ editor: Some(cell), agent })) =>
    let saved = cell.editor.zipper;
    check(
      bool,
      "nonempty serialization",
      false,
      String.is_empty(saved.zipper),
    );
    let editor = {
      ...cell.editor,
      zipper: {
        ...saved,
        zipper: "(",
      },
    };
    Persist.save_slide_kind(
      "scratch",
      name,
      CodePersist({
        editor:
          Some({
            ...cell,
            editor,
          }),
        agent,
      }),
    );
  | None
  | Some(DrvPersist(_) | CodePersist({ editor: None, _ })) =>
    fail("expected a saved code slide")
  };

/* The backup supplies the damaged program, leaving the other slide intact. */
let recovered = (pad: Pad.t, text, neighbour) => {
  damage(pad.name);
  let deck = load();
  check(int, "current after damage", 0, deck.current);
  let opened =
    Persist.hydrate_current(
      ~settings,
      "scratch",
      {
        ...deck,
        current: 1,
      },
    );
  check_text("recovered program", text, zipper(current(opened)));
  same_zipper(
    "neighbour in memory",
    neighbour,
    List.nth_exn(opened.scratchpads, 0),
  );
  same_zipper("saved neighbour", neighbour, current(load()));
};

let roundtrip = deck => {
  let file =
    Persist.export_all("scratch", ~default_names=[], ~default_current=0);
  HazelDB.kv_clear();
  Persist.import_all(
    "scratch",
    Updated.decode_sexp_import(ScratchMode.Model.persistent_of_sexp, file),
  );
  same_deck(deck, load());
};

let archive_roundtrip =
  QuickAndSlow.law(
    ~aims,
    ~quick=2,
    ~parts=10,
    ~count=200,
    "export restores every slide and a damaged zipper still has its program",
    programs,
    with_pad((pad, text) => {
      let deck = save_pair(pad);
      roundtrip(deck);
      /* Sorting by name or always opening the last slide would pass the first check. */
      let reversed = save(0, List.rev(deck.scratchpads));
      roundtrip(reversed);
      recovered(pad, text, current(reversed));
    }),
  );

let truncated_share = () =>
  with_query("name=Bad&share=100%25", () =>
    check(
      option(pair(string, string)),
      "invalid escape",
      None,
      ScratchMode.read_share(),
    )
  );

let save_text = (m: ScratchMode.Model.t, text) => {
  let seg = Haz3lcore.FastParse.of_text(~root=Exp, text) |> Option.value_exn;
  let pad = code_pad(current(m).name, Haz3lcore.Zipper.unzip(seg));
  let scratchpads = Util.ListUtil.put_nth(m.current, pad, m.scratchpads);
  Editors.Store.save(
    ~autosave=true,
    Scratch({
      ...m,
      scratchpads,
    }),
  );
};

let with_link = (query, f) => {
  open Js_of_ocaml;
  let location = Js.Unsafe.get(FakePage.window, "location");
  let replace = (_, _, url: Js.t(Js.js_string)) =>
    Js.Unsafe.set(location, "href", url);
  let history =
    Js.Unsafe.obj([|
      ("replaceState", Js.Unsafe.inject(Js.wrap_callback(replace))),
    |]);
  HazelDB.kv_clear();
  Exn.protect(
    ~finally=HazelDB.kv_clear,
    ~f=() => {
      save_text(Editors.Store.load_scratch(~settings), "42");
      with_query(query, () =>
        FakePage.with_props(FakePage.window, [("history", history)], () =>
          f(() => Js.to_string(Js.Unsafe.get(location, "href")))
        )
      );
    },
  );
};

let load_pad = () =>
  switch (Editors.Store.load(~settings, ~instructor_mode=false)) {
  | Scratch(m) => m
  | _ => fail("expected scratch mode")
  };

let check_current = (name, text, m: ScratchMode.Model.t) => {
  let pad = current(m);
  check(string, "current name", name, pad.name);
  check(string, name, text, pad_text(pad));
};

let reload_share = () =>
  with_link("name=Scratchpad%201&share=999", address => {
    let mine = "Scratchpad 1";
    let shared = mine ++ " (shared)";
    let opened = load_pad();
    check_current(shared, "999", opened);
    check(
      string,
      "before startup finishes",
      "https://hazel.org/?name=Scratchpad%201&share=999",
      address(),
    );
    Editors.Store.link_followed(Scratch(opened));
    check(string, "link consumed", "https://hazel.org/", address());
    check_current(shared, "999", load_pad());
    save_text(opened, "9991");
    let reloaded = load_pad();
    check_current(shared, "9991", reloaded);
    check_current(
      mine,
      "42",
      ScratchMode.Persist.hydrate_current(
        ~settings,
        "scratch",
        {
          ...reloaded,
          current: 0,
        },
      ),
    );
  });

let malformed_share = () =>
  with_link("x&name=bad&share=%E0%A4%A&y=%20+#frag", address => {
    let loaded = load_pad();
    check_current("Scratchpad 1", "42", loaded);
    check(
      list(string),
      "no new pad",
      ["Scratchpad 1"],
      ScratchMode.Model.scratchpad_names(loaded),
    );
    check(
      string,
      "only link removed",
      "https://hazel.org/?x&y=%20+#frag",
      address(),
    );
  });

let tests = (
  "ExportAll",
  share_roundtrip
  @ archive_roundtrip
  @ [
    test_case(
      "refuse incompatible versions before Import All",
      `Quick,
      incompatible_import,
    ),
    test_case(
      "reload keeps edits after opening a link",
      `Quick,
      reload_share,
    ),
    test_case("an unreadable link is removed", `Quick, malformed_share),
    test_case(
      "a share link with invalid URL encoding is ignored",
      `Quick,
      truncated_share,
    ),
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
      "tutorial work survives export + import before Tutorial is opened",
      `Quick,
      tutorial_work_round_trips(~every=false),
    ),
    test_case(
      "tutorial work survives export + import, with every lesson",
      `Slow,
      tutorial_work_round_trips(~every=true),
    ),
    test_case(
      "only an instructor's tutorial export holds hidden tests",
      `Quick,
      hidden_tests_are_exported_to_instructors_only,
    ),
    test_case(
      "configuration survives export + import",
      `Quick,
      configuration_round_trips,
    ),
    test_case(
      "an untouched configuration stays untouched after export + import",
      `Quick,
      untouched_configuration_stays_untouched,
    ),
    test_case(
      "unreadable stored configuration stays out of submissions",
      `Quick,
      export_uses_loaded_configuration,
    ),
    test_case(
      "exports require the current version and all fields",
      `Quick,
      reject_old_exports,
    ),
    test_case(
      "saved editors require the current version",
      `Quick,
      reject_old_editors,
    ),
    test_case(
      "Share on a derivation slide removes the share params",
      `Quick,
      share_params_need_text,
    ),
  ],
);
