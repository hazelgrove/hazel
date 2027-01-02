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
    all |> Export.yojson_of_all |> Yojson.Safe.to_string,
    ~exercise_specs=ExerciseSettings.exercises,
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
  let edited = "# my shortcuts #\nlet my_shortcuts =\n  ^^probe(1)\nin my_shortcuts";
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
    CM.StoreConfig.export(),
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

let drop_configuration = (json: Yojson.Safe.t): Yojson.Safe.t =>
  switch (json) {
  | `Assoc(fields) =>
    `Assoc(
      List.filter(
        ~f=((k, _)) => !String.equal(k, "configuration"),
        fields,
      ),
    )
  | _ => fail("export is not a JSON object")
  };

/* exports made before the configuration field existed still import */
let pre_configuration_export_imports = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
  let all =
    export()
    |> Export.yojson_of_all
    |> drop_configuration
    |> Export.all_of_yojson;
  check(string, "configuration defaults to empty", "", all.configuration);
};

/* ...and leave the Configuration already stored alone */
let pre_configuration_import_keeps_configuration = () => {
  HazelDB.kv_clear();
  leave_out_lessons();
  let old_export =
    export()
    |> Export.yojson_of_all
    |> drop_configuration
    |> Export.all_of_yojson;
  let edited = edited_config();
  CM.StoreConfig.save(edited);
  import(old_export);
  check(
    string,
    "stored configuration is unchanged",
    CM.StoreConfig.serialize(edited),
    CM.StoreConfig.export(),
  );
};

let share_link_testable = {
  let pp = (fmt, link: ScratchMode.share_link) =>
    switch (link) {
    | No_link => Format.fprintf(fmt, "No_link")
    | Incomplete => Format.fprintf(fmt, "Incomplete")
    | Program({ name, text }) =>
      Format.fprintf(fmt, "Program(%S, %S)", name, text)
    };
  let equal = (a: ScratchMode.share_link, b: ScratchMode.share_link) =>
    switch (a, b) {
    | (No_link, No_link)
    | (Incomplete, Incomplete) => true
    | (Program(a), Program(b)) =>
      String.equal(a.name, b.name) && String.equal(a.text, b.text)
    | (No_link, Incomplete | Program(_))
    | (Incomplete, No_link | Program(_))
    | (Program(_), No_link | Incomplete) => false
    };
  testable(pp, equal);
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

let share_query = pad =>
  ScratchMode.Update.share_query(pad) |> Option.value_exn;

let follow_share = (pad: ScratchMode.Scratchpad.t, model) => {
  let query = share_query(pad);
  check(bool, "n comes first", true, String.is_prefix(query, ~prefix="n="));
  with_query(query, () =>
    switch (ScratchMode.read_share()) {
    | Program({ name, text }) =>
      ScratchMode.add_shared(~settings, ~name, ~text, model)
    | No_link
    | Incomplete => fail("expected a readable share link: " ++ query)
    }
  );
};

let code_pad = (name, zipper) => {
  let editor =
    CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(zipper, ~root=Exp));
  ScratchMode.Scratchpad.mk_code(~name, ~editor, ());
};

let pad_text = (pad: ScratchMode.Scratchpad.t) =>
  switch (pad.kind) {
  | Code({ editor, _ }) => CellEditor.Model.to_string(editor)
  | Drv(_) => fail("expected code")
  };

let share_cases =
  QCheck.triple(
    Test_MenhirFuzz.arb_fuzzed,
    QCheck.int_bound(3),
    QCheck.bool,
  );

let generated_pad = (((text, choices), lines, nested)) => {
  open Haz3lcore;
  let text = QCheck_Util.fuzz_whitespace(choices, text);
  /* Put the probes on two distinct expressions even if the random
     expression has no suitable probe target. */
  let text = nested ? "let x = ^^probe(1 + ^^probe(2)) in " ++ text : text;
  let text = text ++ String.make(lines, '\n');
  /* parse_text strips the writer's final newline. Keep the generated ones. */
  let zipper =
    PersistentZipper.parse_text(~source="share", ~root=Exp, text ++ "\n")
    |> Option.value_exn;
  if (nested) {
    check(
      int,
      "two manual probes before sharing",
      2,
      List.length(zipper.refractors.manuals),
    );
  };
  code_pad("Mine", zipper);
};

let single_escape_share = query => {
  let (head, share) = String.rsplit2_exn(query, ~on='&');
  let value = String.chop_prefix_exn(share, ~prefix="share=");
  head ++ "&share=" ++ Js_of_ocaml.Url.urldecode(value);
};

let cut_of_query = (~allow_full, (input, cut, single_escape)) => {
  let pad = generated_pad(input);
  let query = share_query(pad);
  let query = single_escape ? single_escape_share(query) : query;
  let min_len = String.length("n=");
  let span = String.length(query) - min_len + (allow_full ? 1 : 0);
  let len = min_len + cut mod span;
  (pad, query, String.prefix(query, len));
};

let cuts = QCheck.triple(share_cases, QCheck.int_bound(65535), QCheck.bool);

let arbitrary_text = {
  let piece =
    QCheck.Gen.oneof_list([
      ":",
      "%",
      "&",
      "=",
      "+",
      "#",
      " ",
      "\n",
      "λ",
      "中",
      "18:Int",
      "3:Int",
    ]);
  let gen =
    QCheck.Gen.(
      oneof_weighted([
        (2, string_printable),
        (
          2,
          map2(
            (a, b) => Int.to_string(String.length(b)) ++ ":" ++ b ++ a,
            string_printable,
            string_printable,
          ),
        ),
        (
          2,
          map3(
            (a, p, b) => a ++ p ++ b,
            string_printable,
            piece,
            string_printable,
          ),
        ),
        (1, map(fst, Test_MenhirFuzz.arb_fuzzed.gen)),
      ])
    );
  QCheck.make(~print=QCheck.Print.string, ~shrink=QCheck.Shrink.string, gen);
};

let dev_share_query = (~with_name, text) =>
  (with_name ? [("name", "Mine")] : [])
  @ [("share", Util.StringUtil.compress(text))]
  |> Js_of_ocaml.Url.encode_arguments;

/* Every link that Encode Scratchpad in URL writes opens its program and
   reopens an existing identical scratchpad without making a copy. */
let encoded_link_opens_its_program = input => {
  let pad = generated_pad(input);
  let empty: ScratchMode.Model.t = {
    current: 0,
    scratchpads: [],
  };
  let opened = follow_share(pad, empty);
  check(
    string,
    "shared text",
    pad_text(pad),
    pad_text(List.nth_exn(opened.scratchpads, opened.current)),
  );
  let own =
    follow_share(
      pad,
      {
        ...empty,
        scratchpads: [pad],
      },
    );
  check(
    list(string),
    "no copy",
    ["Mine"],
    ScratchMode.Model.scratchpad_names(own),
  );
  true;
};

/* Cutting any suffix off a share link that leaves at least `n=` never opens
   another program: it is refused, or opens the same program when only an
   empty suffix was cut. */
let cut_never_opens_other_program = input => {
  let (pad, query, prefix) = cut_of_query(~allow_full=true, input);
  switch (ScratchMode.read_share_query(prefix)) {
  | Incomplete => true
  | Program({ name, text }) =>
    String.length(prefix) == String.length(query)
    && String.equal(name, pad.name)
    && String.equal(text, pad_text(pad))
  | No_link => false
  };
};

/* Without `n`, a share link behaves as on dev for any text. */
let link_without_n_opens_any_text = ((with_name, text)) => {
  let query = dev_share_query(~with_name, text);
  let expected_name = with_name ? "Mine" : "Unknown Share";
  switch (ScratchMode.read_share_query(query)) {
  | Program({ name, text: got }) =>
    String.equal(name, expected_name) && String.equal(got, text)
  | Incomplete
  | No_link => false
  };
};

let share_roundtrip =
  QuickAndSlow.law(
    ~quick=6,
    ~count=200,
    "every link that Encode Scratchpad in URL writes opens its program",
    share_cases,
    encoded_link_opens_its_program,
  )
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=200,
      "cutting a share link past n= never opens another program",
      cuts,
      cut_never_opens_other_program,
    )
  @ QuickAndSlow.law(
      ~quick=20,
      ~count=200,
      "a link without n behaves as on dev for any text",
      QCheck.pair(QCheck.bool, arbitrary_text),
      link_without_n_opens_any_text,
    );

let complete_share = () =>
  List.iter(
    [
      ("n=0&share=", ""),
      ("n=2&share=%25CE%25BB", "λ"),
      ("n=3&share=1%253A2", "1:2"),
      ("share=", ""),
    ],
    ~f=((query, text)) =>
    check(
      share_link_testable,
      query,
      Program({
        name: "Unknown Share",
        text,
      }),
      ScratchMode.read_share_query(query),
    )
  );

let truncated_share = () => {
  List.iter(
    [
      "n=5&name=Bad&share=1%20%2B%20",
      "n=2&name=Bad&share=999",
      "n=4&name=Bad&share=100%25",
      "name=Bad&share=100%25",
      "n=5&name=Bad",
      "n=5&name=Bad&share",
      "n=&name=Bad&share=x",
      "n=abc&name=Bad&share=x",
      "n=-1&name=Bad&share=",
      "n=01&name=Bad&share=x",
      "n=+1&name=Bad&share=x",
      "n",
      "share",
    ],
    ~f=query =>
    check(
      share_link_testable,
      query,
      Incomplete,
      ScratchMode.read_share_query(query),
    )
  );
  List.iter(["", "x=1", "name=OnlyName"], ~f=query =>
    check(
      share_link_testable,
      query,
      No_link,
      ScratchMode.read_share_query(query),
    )
  );
};

let save_text = (m: ScratchMode.Model.t, text) => {
  let zipper =
    Haz3lcore.MarkerParse.of_text(~root=Exp, text) |> Option.value_exn;
  let pad = code_pad(List.nth_exn(m.scratchpads, m.current).name, zipper);
  let scratchpads = Util.ListUtil.put_nth(m.current, pad, m.scratchpads);
  Editors.Store.save(
    ~autosave=true,
    Scratch({
      ...m,
      scratchpads,
    }),
  );
};

let with_link = (~warnings=[], query, f) => {
  open Js_of_ocaml;
  let location = Js.Unsafe.get(FakePage.window, "location");
  let replace = (_, _, url: Js.t(Js.js_string)) =>
    Js.Unsafe.set(location, "href", url);
  let seen = ref([]);
  let alert = msg => seen := [Js.to_string(msg), ...seen^];
  let history =
    Js.Unsafe.obj([|
      ("replaceState", Js.Unsafe.inject(Js.wrap_callback(replace))),
      ("pushState", Js.Unsafe.inject(Js.wrap_callback(replace))),
    |]);
  TestStore.with_clean_store(
    () => {
      save_text(Editors.Store.load_scratch(~settings), "42");
      with_query(query, () =>
        FakePage.with_props(
          FakePage.window,
          [
            ("history", history),
            ("alert", Js.Unsafe.inject(Js.wrap_callback(alert))),
          ],
          () => {
            f(() => Js.to_string(Js.Unsafe.get(location, "href")));
            check(list(string), "warnings", warnings, List.rev(seen^));
          },
        )
      );
    },
    (),
  );
};

let load_pad = () =>
  switch (Editors.Store.load(~settings, ~instructor_mode=false)) {
  | Scratch(m) => m
  /* Only Scratch can expose the imported scratchpad, whatever modes are added. */
  | _ => fail("expected scratch mode")
  };

let check_current = (name, text, m: ScratchMode.Model.t) => {
  let pad = List.nth_exn(m.scratchpads, m.current);
  check(string, "current name", name, pad.name);
  check(string, name, text, pad_text(pad));
};

/* Share puts `n` first together with `name` and `share`. A derivation slide
   has no text to share, so it removes all three: a previously shared slide's
   link must not survive Share on this one. */
let share_params_need_text = () =>
  with_link("x&y=%20+#frag", address => {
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
    let code_slide = load(code_slides);
    check(bool, "a code slide", false, is_drv(code_slide));
    ScratchMode.Update.encode_scratch_slide({
      current: 0,
      scratchpads: [code_slide],
    });
    let expected =
      ScratchMode.write_share(
        ~name=code_slide.name,
        ~text=pad_text(code_slide),
      );
    check(
      string,
      "code slide writes n, name, share before other fields",
      "https://hazel.org/?" ++ expected ++ "&x&y=%20+#frag",
      address(),
    );
    let drv_slide = load(drv_slides);
    check(bool, "a derivation slide", true, is_drv(drv_slide));
    ScratchMode.Update.encode_scratch_slide({
      current: 0,
      scratchpads: [drv_slide],
    });
    check(
      string,
      "derivation slide removes n, name and share",
      "https://hazel.org/?x&y=%20+#frag",
      address(),
    );
  });

/* Programs containing `:` such as `18:Int` and `3:Int` open both with and
   without `n`, and never have a leading `N:` stripped. */
let colon_programs = () =>
  List.iter(
    ["18:Int", "3:Int"],
    ~f=text => {
      let encoded = ScratchMode.write_share(~name="Example", ~text);
      check(
        share_link_testable,
        text ++ " with n (encoded)",
        Program({
          name: "Example",
          text,
        }),
        ScratchMode.read_share_query(encoded),
      );
      check(
        share_link_testable,
        text ++ " with n (single-escaped)",
        Program({
          name: "Unknown Share",
          text,
        }),
        ScratchMode.read_share_query(
          "n=" ++ Int.to_string(String.length(text)) ++ "&share=" ++ text,
        ),
      );
      check(
        share_link_testable,
        text ++ " with wrong n",
        Incomplete,
        ScratchMode.read_share_query("n=3&share=" ++ text),
      );
      check(
        share_link_testable,
        text ++ " without n (raw)",
        Program({
          name: "Unknown Share",
          text,
        }),
        ScratchMode.read_share_query("share=" ++ text),
      );
      check(
        share_link_testable,
        text ++ " without n (dev-encoded)",
        Program({
          name: "Mine",
          text,
        }),
        ScratchMode.read_share_query(dev_share_query(~with_name=true, text)),
      );
      with_link("share=" ++ text, _ =>
        check_current("Unknown Share", text, load_pad())
      );
      with_link(encoded, _ => check_current("Example", text, load_pad()));
    },
  );

let reload_share = () =>
  Test_HazelDB.with_database(settle =>
    with_link("n=3&name=Scratchpad%201&share=999", address => {
      let mine = "Scratchpad 1";
      let shared = mine ++ " (shared)";
      let opened = load_pad();
      check_current(shared, "999", opened);
      let link = "https://hazel.org/?n=3&name=Scratchpad%201&share=999";
      check(string, "before startup finishes", link, address());
      Editors.Store.link_followed(Scratch(opened));
      check(string, "before the save is certain", link, address());
      settle(~failing=[]);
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
    })
  );

/* A link is the only copy of its program until the program is saved. */
let failed_save_keeps_link = () =>
  Test_HazelDB.with_database(settle =>
    with_link("n=3&name=Example&share=999", address => {
      let link = address();
      Editors.Store.link_followed(Scratch(load_pad()));
      settle(
        ~failing=[ScratchMode.Persist.slide_key("scratch", "Example")],
      );
      check(string, "link kept", link, address());
    })
  );

/* Share can put another link in the address before the save ends. */
let new_link_is_kept = () =>
  List.iter([("Example", "8"), ("New", "999")], ~f=((name, text)) =>
    Test_HazelDB.with_database(settle =>
      with_link("n=3&name=Example&share=999", address => {
        Editors.Store.link_followed(Scratch(load_pad()));
        let zipper =
          Haz3lcore.MarkerParse.of_text(~root=Exp, text) |> Option.value_exn;
        ScratchMode.Update.encode_scratch_slide({
          current: 0,
          scratchpads: [code_pad(name, zipper)],
        });
        let link = address();
        settle(~failing=[]);
        check(string, "the new link", link, address());
      })
    )
  );

let share_utf8 = () => {
  with_link("n=3&name=Example&share=%E4%B8%AD", _ =>
    check_current("Example", "中", load_pad())
  );
  with_link(
    ~warnings=["This share link is incomplete."],
    "n=3&name=Example&share=%E4",
    address => {
      check_current("Scratchpad 1", "42", load_pad());
      check(
        string,
        "n, name, share cleared",
        "https://hazel.org/",
        address(),
      );
    },
  );
};

let truncated_name = () =>
  Test_HazelDB.with_database(settle =>
    with_link("n=1&name=%E4&share=8", address => {
      let opened = load_pad();
      check_current("Unknown Share", "8", opened);
      Editors.Store.link_followed(Scratch(opened));
      settle(~failing=[]);
      check(string, "link consumed", "https://hazel.org/", address());
      check_current("Unknown Share", "8", load_pad());
    })
  );

let rejected_in_tutorial = () =>
  with_link(
    ~warnings=["This share link is incomplete."],
    "n=5&name=Example&share=1%2520%252B%2520",
    address => {
      Editors.StoreMode.save(Tutorial);
      switch (Editors.Store.load(~settings, ~instructor_mode=false)) {
      | Tutorial(_) => ()
      /* Any mode other than the saved Tutorial, including a new one, is a switch. */
      | _ => fail("rejecting a share must keep the saved Tutorial session")
      };
      check(
        string,
        "n, name, share cleared",
        "https://hazel.org/",
        address(),
      );
    },
  );

/* A broken link leaves the original scratchpad and unrelated URL fields intact across reloads. */
let rejects_at_startup = (~exact_url=true, query) =>
  with_link(
    ~warnings=["This share link is incomplete."],
    "x&" ++ query ++ "&y=%20+#frag",
    address => {
      let loaded = load_pad();
      check_current("Scratchpad 1", "42", loaded);
      check(
        list(string),
        "no new pad",
        ["Scratchpad 1"],
        ScratchMode.Model.scratchpad_names(loaded),
      );
      check(
        share_link_testable,
        "link cleared",
        No_link,
        ScratchMode.read_share(),
      );
      if (exact_url) {
        check(
          string,
          "only link removed",
          "https://hazel.org/?x&y=%20+#frag",
          address(),
        );
      } else {
        let addr = address();
        check(
          bool,
          "keeps leading field",
          true,
          String.is_prefix(addr, ~prefix="https://hazel.org/?x&"),
        );
        check(
          bool,
          "keeps trailing field and fragment",
          true,
          String.is_suffix(addr, ~suffix="&y=%20+#frag"),
        );
      };
      check_current("Scratchpad 1", "42", load_pad());
    },
  );

let malformed_share = () =>
  List.iter(
    [
      "n",
      "n=",
      "n=5&name=bad",
      "n=5&name=bad&share",
      "n=5&name=bad&share=1",
      "name=bad&share",
      "name=bad&share=%E0%A4%A",
    ],
    ~f=rejects_at_startup(~exact_url=true),
  );

let tests = (
  "ExportAll",
  share_roundtrip
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=50,
      "a truncated share leaves the saved pad and other URL fields intact",
      cuts,
      input => {
        let (_, _, prefix) = cut_of_query(~allow_full=false, input);
        rejects_at_startup(~exact_url=false, prefix);
        true;
      },
    )
  @ [
    test_case(
      "programs with colons open with and without n",
      `Quick,
      colon_programs,
    ),
    test_case(
      "reload keeps edits after opening a link",
      `Quick,
      reload_share,
    ),
    test_case(
      "a link stays while its program is not saved",
      `Quick,
      failed_save_keeps_link,
    ),
    test_case(
      "a link made before the save ends is kept",
      `Quick,
      new_link_is_kept,
    ),
    test_case(
      "a cut UTF-8 sequence cannot become a replacement character",
      `Quick,
      share_utf8,
    ),
    test_case(
      "a rejected share preserves Tutorial mode",
      `Quick,
      rejected_in_tutorial,
    ),
    test_case("a cut name leaves the program intact", `Quick, truncated_name),
    test_case("an unreadable link is removed", `Quick, malformed_share),
    test_case(
      "complete empty and non-ASCII links open",
      `Quick,
      complete_share,
    ),
    test_case(
      "invalid n, mismatches, missing share and invalid escapes are rejected",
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
      "exports without a configuration field still parse",
      `Quick,
      pre_configuration_export_imports,
    ),
    test_case(
      "importing an export without configuration keeps the stored one",
      `Quick,
      pre_configuration_import_keeps_configuration,
    ),
    test_case(
      "Share on a derivation slide removes the share params",
      `Quick,
      share_params_need_text,
    ),
  ],
);
