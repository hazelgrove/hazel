open Alcotest;
open Web;
open Util;

/* The assistant's API key stays in the browser it was typed in. These drive
   Logged.Update.update, where actions are logged, and the exporters behind
   the export buttons, against a fake of the browser's database. */

/* Invented. */
let key = "sk-or-v1-invented-key-for-tests-only-7Q2x";
let other_key = "sk-or-v1-another-invented-key-0-9Zk4";

/* Just enough of IndexedDB for HazelDB, and synchronous. The commit callback
   runs when it is set. */
let fake_browser = {|
(function () {
  var before = { confirm: globalThis.confirm, alert: globalThis.alert, indexedDB: globalThis.indexedDB, XMLHttpRequest: globalThis.XMLHttpRequest };
  var alerts = [], writes = 0;
  globalThis.alert = text => alerts.push(text);
  var kv = {}, log = [], headers = [], requests = [], reads = 0;
  function request(result) {
    return { result: result, set onsuccess(f) { if (f) f({}); }, set onerror(f) {}, set onupgradeneeded(f) {} };
  }
  function cursor() {
    var entries = Object.entries(kv), i = 0, f = null;
    return {
      get result() {
        return i < entries.length
          ? { key: entries[i][0], value: entries[i][1], continue: function () { i++; f({}); } }
          : null;
      },
      set onsuccess(g) { f = g; if (g) g({}); },
      set onerror(g) {}
    };
  }
  function store(name) {
    var is_log = name === "log";
    return {
      transaction: { objectStore: store, set oncomplete(f) { if (f) f({}); }, set onabort(f) {} },
      add: function (v, k) { writes++; log.push(v); return request(k); },
      delete: function (k) { writes++; delete kv[k]; return request(null); },
      put: function (v, k) { writes++; kv[k] = v; return request(k); },
      clear: function () { writes++; if (is_log) log = []; else kv = {}; return request(null); },
      getAll: function () { reads++; return request(log.slice()); },
      count: function () { return request(log.length); },
      openCursor: cursor
    };
  }
  var version = 2;
  var db = {
    close: function () {},
    createObjectStore: store,
    deleteObjectStore: function (name) { if (name === "log") log = []; },
    transaction: function () { return { objectStore: store }; }
  };
  globalThis.indexedDB = { open: function (_, next) {
    var success;
    return {
      result: db,
      set onsuccess(f) { success = f; },
      set onerror(f) {},
      set onupgradeneeded(f) {
        if (version < next) f({oldVersion: version, newVersion: next});
        version = next;
        success({});
      }
    };
  } };
  globalThis.XMLHttpRequest = function () {
    var request = { url: "", headers: [], body: "" };
    this.open = function (method, url) { request.url = url; };
    this.setRequestHeader = function (k, v) {
      headers.push(k + ": " + v);
      request.headers.push(k + ": " + v);
    };
    this.send = function (body) { request.body = String(body); requests.push(request); };
  };
  var createURL = URL.createObjectURL, createElement = document.createElement;
  var downloads = [];
  URL.createObjectURL = blob => blob.parts.join("");
  document.createElement = tag => ({
    setAttribute(k, v) { this[k] = v; },
    click() { downloads.push({name: this.download, text: this.href}); }
  });
  globalThis.__fake_browser = {
    retire: function () {
      db.onversionchange({});
      globalThis.confirm = text => { alerts.push(text); return false; };
      return "";
    },
    accept: function () { globalThis.confirm = () => true; return ""; },
    alert: function () { return alerts.splice(0).join("\n"); },
    writes: function () { return String(writes); },
    beforeUpgrade: function () { version = 1; return ""; },
    download: function () {
      if (downloads.length !== 1) throw new Error("Expected one download, got " + downloads.length);
      return JSON.stringify(downloads.pop());
    },
    log: function () { return log.join("\n"); },
    kv: function () { return JSON.stringify(kv); },
    log_reads: function () { return String(reads); },
    headers: function () { return headers.join("\n"); },
    requests: function () { return JSON.stringify(requests); },
    restore: function () {
      URL.createObjectURL = createURL;
      document.createElement = createElement;
      Object.assign(globalThis, before);
      delete globalThis.__fake_browser;
    }
  };
})()
|};

let ask_browser = (what: string): string =>
  Js_of_ocaml.Js.Unsafe.meth_call(
    Js_of_ocaml.Js.Unsafe.eval_string("globalThis.__fake_browser"),
    what,
    [||],
  )
  |> Js_of_ocaml.Js.to_string;

let in_browser = (f: unit => 'a): 'a => {
  let log_count = LogCount.get();
  let probe_settings = Haz3lcore.ProbeProj.Settings.s^;
  Test_HazelDB.forget_memory();
  ignore(Js_of_ocaml.Js.Unsafe.eval_string(fake_browser));
  Exn.protect(
    ~f,
    ~finally=() => {
      /* Importing a log ends on a Probes lesson; leave it, or later suites
         start in it */
      TutorialSlideInit.maybe_apply_on_change(
        ~autoprobe=Haz3lcore.AutoProbe.Off,
        ~set_autoprobe=_ => (),
        None,
      );
      ignore(Js_of_ocaml.Js.Unsafe.eval_string("__fake_browser.restore()"));
      Test_HazelDB.forget_memory();
      LogCount.set(log_count);
      Haz3lcore.ProbeProj.Settings.s := probe_settings;
    },
  );
};

let update =
  Logged.Update.update(
    ~prepare_log=Log.prepare_import,
    ~get_log_and=Log.get_and,
  );

/* Runs an action, and those it schedules */
let rec apply = (model, action) => {
  let queue = ref([]);
  let schedule_action = a => queue := [a, ...queue^];
  let next = update(~schedule_action, action, model);
  List.fold(List.rev(queue^), ~init=next.model, ~f=apply);
};

let reload = (): Logged.Model.t => {
  Test_HazelDB.forget_memory();
  let model = ref(None);
  HazelDB.kv_load_all(() => model := Some(Logged.Model.load()));
  Option.value_exn(model^);
};

let set_key = (text: string): Page.Update.t =>
  Globals(SetAgentGlobals(SetApiKey(ApiKey.of_input(text))));
let insert = Test_Undo.insert;

let key_of = (model: Logged.Model.t): option(string) =>
  Option.map(
    model.current.current.globals.settings.agent_globals.api_key,
    ~f=ApiKey.reveal,
  );

let check_key = check(option(string));
let contains = (what, text, substring) =>
  check(bool, what, true, String.is_substring(text, ~substring));
let occurrences = (pattern, text) =>
  List.length(String.substr_index_all(text, ~pattern, ~may_overlap=false));
let bearer = "Authorization: Bearer " ++ key;
let check_absent = (what: string, text: string): unit => {
  check(bool, what ++ ": has text", true, String.length(text) > 2);
  check(bool, what, false, String.is_substring(text, ~substring=key));
};

let log_text = (): string => {
  let log = ref("");
  Log.get_and(text => log := text);
  log^;
};

/* A missing download must fail too. */
let download = () => {
  let json = ask_browser("download") |> Yojson.Safe.from_string;
  let field = name => Yojson.Safe.Util.(member(name, json) |> to_string);
  (field("name"), field("text"));
};

/* The same exporter as the Log Control button. */
let submission = (model: Logged.Model.t) => {
  Test_ExportAll.leave_out_lessons();
  Page.Store.export_submission(
    ~get_log_and=Log.get_and,
    model.current.current,
    ~filename=ExerciseSettings.filename,
  );
  download();
};

let current_agent = (model: Logged.Model.t) =>
  Test_SaveLeft.conversation(model.current);

let current_chat = model => {
  let system = current_agent(model).chat_system;
  ChatSystem.Utils.find_chat(system.current, system);
};

/* A scratchpad with a chat in which /key was used */
let ask_for_key = (model: Logged.Model.t): Logged.Model.t => {
  let model =
    apply(model, Editors(SwitchMode(Scratch)))
    |> apply(_, MakeActive(Scratch(Cell(MainEditor))));
  let id = current_chat(model).id;
  apply(model, Editors(Scratch(AgentAction(RunSlashCommandShowKey(id)))));
};

let hint = "…7Q2x";

/* === The settings menu === */

module H = Virtual_dom_test_helpers.Node_helpers;

/* The menu as rendered, with `key` set if there is one */
let menu = api_key => {
  let settings = Settings.Model.init;
  let agent_globals = {
    ...settings.agent_globals,
    api_key,
  };
  let globals =
    Globals.Model.init(
      ~settings={
        ...settings,
        agent_globals,
      },
      (),
    );
  AgentMainMenuView.view(~globals, ~signal=_ => Ui_effect.Ignore)
  |> H.unsafe_convert_exn;
};

/* How many elements match each of the selectors */
let check_menu = (slot, expected) => {
  let view = menu(slot);
  let matches = selector => List.length(H.select(view, ~selector));
  let selectors = [
    "#agent-api-key-input",
    "input[value]#agent-api-key-input",
    "[data-testid=remove-api-key-btn]",
    "[data-testid=reload-models-btn]",
    "output[role=alert]",
  ];
  check(
    list(int),
    "field, preset, remove, reload, alert",
    expected,
    List.map(selectors, ~f=matches),
  );
  view;
};

let click = (view, selector) => {
  Js_of_ocaml.Js.(
    H.select_first_exn(view, ~selector)
    |> H.trigger(
         ~event_name="onclick",
         ~extra_fields=[
           ("stopPropagation", Unsafe.inject(wrap_callback(() => ()))),
         ],
       )
  );
};

/* The chat export button includes the message's plain-text fallback. */
let export_chat = (model: Logged.Model.t) => {
  let chat = current_chat(model);
  ChatBottomBar.view(
    ~globals=model.current.current.globals,
    ~agent_model=current_agent(model),
    ~agent_inject=_ => Ui_effect.Ignore,
    ~signal=_ => Ui_effect.Ignore,
    ~chunked_chat=ChunkedUIChat.Utils.mk(chat),
    ~current_chat_id=chat.id,
  )
  |> H.unsafe_convert_exn
  |> click(_, "[title=\"Export Messages (JSON)\"]");
  download();
};

let export_action = (model, action) => {
  let _ = apply(model, action);
  download();
};

let other_downloads = model => {
  let docs = apply(model, Editors(SwitchMode(Documentation)));
  let doc = export_action(docs, Editors(Scratch(Export)));
  Test_SidebarDefaults.small_config(~use_small=true, ());
  let config = apply(docs, Editors(SwitchMode(Config)));
  let source = export_action(config, Globals(ExportForInit));
  let tutorial = apply(config, Editors(SwitchMode(Tutorial)));
  let lesson = action => export_action(tutorial, Editors(Tutorial(action)));
  let lessons = [
    ("tutorial", lesson(ExportSubmission)),
    ("tutorial module", lesson(ExportModule)),
    ("tutorial transition", lesson(ExportTransitionary)),
  ];
  let exercises = apply(tutorial, Editors(SwitchMode(Exercises)));
  let exercise = action =>
    export_action(exercises, Editors(Exercises(action)));
  lessons
  @ [
    ("documentation", doc),
    ("configuration", source),
    ("exercise", exercise(ExportSubmission)),
    ("exercise module", exercise(ExportModule)),
    ("exercise transition", exercise(ExportTransitionary)),
  ];
};

let files_and_logs = (model, file) => {
  let common = [
    ("sender", ("sender.json", file)),
    ("chat", export_chat(model)),
    ("scratchpad", export_action(model, Editors(Scratch(Export)))),
    ("source", export_action(model, Globals(ExportForInit))),
    ("Log Control", submission(model)),
  ];
  /* Log Control uses the submission writer. Exercise the other callers
     and the instructor downloads in the full run. */
  let more = QuickAndSlow.is_quick_run ? [] : other_downloads(model);
  common
  @ more
  @ [
    ("log", ("entries", log_text())),
    ("stored log", ("entries", ask_browser("log"))),
  ];
};

/* A key set here and one used in a second browser are absent from every export and log. */
let no_key_in_exports = (~local, ~imported, files) =>
  List.iter(files, ~f=((what, (name, text))) =>
    List.iter([local, imported], ~f=key =>
      if (String.is_empty(text)
          || String.is_substring(name, ~substring=key)
          || String.is_substring(text, ~substring=key)) {
        QCheck.Test.fail_reportf("no_key_in_exports: %s (%s)", what, name);
      }
    )
  );

/* Importing settings and a chat leaves the recipient's own key in use. */
let import_keeps_key = (~local, model) =>
  if (!Option.equal(String.equal, Some(local), key_of(model))) {
    QCheck.Test.fail_report("import_keeps_key");
  };

let keys = {
  open QCheck;
  let key = prefix =>
    Gen.map(
      suffix => "sk-or-v1-" ++ prefix ++ suffix,
      Gen.string_size(~gen=Gen.char_range('a', 'z'), Gen.int_range(12, 64)),
    );
  pair(
    make(~print=Print.string, key("a")),
    make(~print=Print.string, key("b")),
  );
};

/* Every JSON download uses the same envelope. */
let json_downloads = files =>
  List.iter(files, ~f=((_, (name, data))) =>
    if (String.is_suffix(name, ~suffix=".json")) {
      ignore(ExportFormat.read(Fn.id, data));
    }
  );

let sender_file = imported =>
  in_browser(() => {
    let all = Test_LivePage.small_export(Off);
    let sender = reload() |> apply(_, set_key(imported)) |> ask_for_key;
    Page.Store.save(sender.current.current);
    Export.to_json({
      ...all,
      settings: Settings.Store.export(),
      scratch:
        ScratchMode.Persist.export_all(
          "scratch",
          ~default_names=[],
          ~default_current=0,
        ),
      log: log_text(),
    })
    |> Yojson.Safe.to_string;
  });

let private_keys = ((local, imported)) => {
  let file = sender_file(imported);
  in_browser(() => {
    let model = reload() |> apply(_, set_key(local));
    check(string, "no key action", "", ask_browser("log"));
    let model = apply(model, Globals(FinishImportAll(Some(file))));
    import_keeps_key(~local, model);
    let model = apply(ask_for_key(model), insert("1"));
    let files = files_and_logs(model, file);
    no_key_in_exports(~local, ~imported, files);
    json_downloads(files);
    let saved = ask_browser("kv");
    check(int, "local key only once", 1, occurrences(local, saved));
    check(int, "no imported key saved", 0, occurrences(imported, saved));
    let (_, chat) = List.Assoc.find_exn(files, "chat", ~equal=String.equal);
    check(int, "both hints", 2, occurrences("OpenRouter API key: ", chat));
    import_keeps_key(~local, reload());
    true;
  });
};

/* Every field, including the exercise and log, survives the file round trip. */
let all_round_trip = (all, file) =>
  if (!Poly.equal(all, Export.parse_all(file))) {
    QCheck.Test.fail_report("all_round_trip");
  };

/* Replay gets every action back, in order, with its timestamp. */
let log_round_trip = (log, file) =>
  if (!
        Sexplib.Sexp.equal(
          Sexplib.Sexp.of_string(log),
          Log.Entry.sexp_of_s(Log.read(file)),
        )) {
    QCheck.Test.fail_report("log_round_trip");
  };

/* Importing the slide into a changed editor restores the exported program. */
let slide_round_trip = (model, file) => {
  let cell = (m: Logged.Model.t) => {
    let pads = Test_SaveLeft.scratchpads(m.current);
    switch (List.nth_exn(pads.scratchpads, pads.current).kind) {
    | Code({ editor, _ }) => CellEditor.Model.persist(editor)
    | Drv(_) => fail("expected code")
    };
  };
  let edited = apply(model, insert("9"));
  let restored =
    apply(edited, Editors(Scratch(FinishImportScratchpad(Some(file)))));
  if (Poly.equal(cell(model), cell(edited))
      || !Poly.equal(cell(model), cell(restored))) {
    QCheck.Test.fail_report("slide_round_trip");
  };
};

/* Export for Init writes the editor text verbatim, even after embedding it as a slide. */
let source_round_trip = (model: Logged.Model.t) => {
  let (_, source) = export_action(model, Globals(ExportForInit));
  let text =
    Haz3lcore.PersistentZipper.to_string(Test_Undo.zipper(model.current));
  check(string, "source_round_trip: editor text", text ++ "\n", source);
  ScratchMode.Persist.save_meta(
    "doc",
    {
      current: 0,
      names: ["Example"],
    },
  );
  TestStore.save_code_slide("doc", "Example", source);
  let docs = apply(model, Editors(SwitchMode(Documentation)));
  check(
    pair(string, string),
    "source_round_trip: embedded slide",
    ("Example.hz", source),
    export_action(docs, Globals(ExportForInit)),
  );
};

/* A refusal reports once and leaves the page, both stacks, log and store untouched. */
let refuses = (model, kind, action) => {
  let stores = () => (
    ask_browser("kv"),
    ask_browser("log"),
    ask_browser("writes"),
    LogCount.get(),
  );
  let cache = HazelDB.cache^;
  let before = stores();
  let after =
    update(
      ~schedule_action=_ => fail("scheduled on refusal"),
      action,
      model,
    );
  if (after.is_edit
      || after.logged
      || after.historic
      || !phys_equal(model, after.model)
      || !phys_equal(cache, HazelDB.cache^)
      || !Poly.equal(before, stores())
      || !String.equal(ask_browser("alert"), ExportFormat.message)) {
    QCheck.Test.fail_reportf("refuses: %s", kind);
  };
};

let damaged = file => {
  let json = Yojson.Safe.from_string(file);
  let v = Yojson.Safe.Util.(member("format", json) |> to_int);
  let payload = Yojson.Safe.Util.member("data", json);
  [
    (
      "wrong number",
      Yojson.Safe.to_string(
        `Assoc([("format", `Int(v + 1)), ("data", payload)]),
      ),
    ),
    ("no number", Yojson.Safe.to_string(`Assoc([("data", payload)]))),
    ("unwrapped", Yojson.Safe.to_string(payload)),
    ("cut", String.drop_suffix(file, 1)),
  ];
};

let refuses_each = (model, slide, file) => {
  let test = (name, data, import) =>
    List.iter(damaged(data), ~f=((fault, bad)) =>
      refuses(model, name ++ " " ++ fault, import(Some(bad)))
    );
  test("slide", slide, f =>
    Editors(Scratch(FinishImportScratchpad(f)))
  );
  test("submission / Export All", file, f =>
    Globals(FinishImportAll(f))
  );
  test("log", file, f =>
    Globals(Log(FinishImport(f)))
  );
};

/* Refuse a damaged field or a selection that cannot be opened. */
let refuses_components = (model, all: Export.all) => {
  let cut = s => String.drop_suffix(s, 1);
  let slides = names =>
    (
      0,
      List.map(names, ~f=name =>
        ScratchMode.Scratchpad.{
          name,
          kind:
            CodePersist({
              editor: None,
              agent: None,
            }),
        }
      ),
    )
    |> ScratchMode.Model.sexp_of_persistent
    |> Sexplib.Sexp.to_string;
  let invalid_selection = (read, write, data, select) =>
    data
    |> Sexplib.Sexp.of_string
    |> read
    |> select
    |> write
    |> Sexplib.Sexp.to_string;
  let config = configuration => (
    "configuration",
    {
      ...all,
      configuration,
    },
  );
  List.iter(
    [
      (
        "settings",
        {
          ...all,
          settings: cut(all.settings),
        },
      ),
      (
        "explanation",
        {
          ...all,
          explainThisModel: cut(all.explainThisModel),
        },
      ),
      (
        "scratch",
        {
          ...all,
          scratch: cut(all.scratch),
        },
      ),
      (
        "documentation",
        {
          ...all,
          documentation: cut(all.documentation),
        },
      ),
      (
        "list key",
        {
          ...all,
          scratch: slides(["_meta"]),
        },
      ),
      (
        "chat key",
        {
          ...all,
          documentation: slides(["A", "A:agent"]),
        },
      ),
      (
        "repeated name",
        {
          ...all,
          scratch: slides(["A", "A"]),
        },
      ),
      (
        "unknown lesson",
        {
          ...all,
          tutorial:
            TutorialsMode.Store.(
              invalid_selection(
                exercise_export_of_sexp,
                sexp_of_exercise_export,
                all.tutorial,
                data =>
                {
                  ...data,
                  cur_exercise: Haz3lcore.Id.invalid,
                }
              )
            ),
        },
      ),
      (
        "unknown exercise",
        {
          ...all,
          exercise:
            ExercisesMode.Store.(
              invalid_selection(
                exercise_export_of_sexp,
                sexp_of_exercise_export,
                all.exercise,
                data =>
                {
                  ...data,
                  cur_exercise: Haz3lcore.Id.invalid,
                }
              )
            ),
        },
      ),
      config(cut(all.configuration)),
      config("(0())"),
      config("(1((Colors())))"),
      config("(-1((Colors())))"),
      (
        "empty scratch",
        {
          ...all,
          scratch: "(0())",
        },
      ),
      (
        "empty documentation",
        {
          ...all,
          documentation: "(0())",
        },
      ),
      (
        "tutorial",
        {
          ...all,
          tutorial: cut(all.tutorial),
        },
      ),
      (
        "exercise",
        {
          ...all,
          exercise: cut(all.exercise),
        },
      ),
      (
        "log",
        {
          ...all,
          log: cut(all.log),
        },
      ),
    ],
    ~f=((field, damaged)) => {
      let data = Export.to_json(damaged) |> Yojson.Safe.to_string;
      refuses(model, field, Globals(FinishImportAll(Some(data))));
    },
  );
};

/* Replay starts with the imported history, followed by later edits. */
let nested_replay = (model, all: Export.all, file, slide) => {
  let text = entries =>
    entries |> Log.Entry.sexp_of_s |> Sexplib.Sexp.to_string;
  let after = (3., insert("3"));
  let entries = action => [(1., insert("1")), (2., action), after];
  let outer = action => {
    let log = text(entries(action));
    Export.to_json({
      ...all,
      log,
    })
    |> Yojson.Safe.to_string;
  };
  let submission = data => Page.Update.Globals(FinishImportAll(Some(data)));
  let scratchpad = data =>
    Page.Update.Editors(Scratch(FinishImportScratchpad(Some(data))));
  log_round_trip(
    text(Log.read(file) @ [after]),
    outer(submission(file)),
  );
  log_round_trip(
    text(entries(scratchpad(slide))),
    outer(scratchpad(slide)),
  );
  let check_damaged = (file, action) =>
    List.iter(
      damaged(file),
      ~f=((fault, bad)) => {
        let data = Some(outer(action(bad)));
        refuses(
          model,
          "nested replay " ++ fault,
          Globals(Log(FinishImport(data))),
        );
        refuses(
          model,
          "nested submission " ++ fault,
          Globals(FinishImportAll(data)),
        );
      },
    );
  check_damaged(file, submission);
  check_damaged(slide, scratchpad);
};

let stores = {
  open QCheck;
  let config =
    oneof_list(
      ~print=
        fun
        | `Broken => "unreadable"
        | `Empty => "empty"
        | `Edited => "edited"
        | `Default => "default",
      [`Broken, `Empty, `Edited, `Default],
    );
  let store = pair(option(nat_small), config);
  pair(store, store);
};

let set_store = ((program, config)) => {
  HazelDB.kv_clear();
  Log.DB.clear_and(() => ());
  Editors.StoreMode.save(Scratch);
  ExercisesMode.StoreExerciseKey.save(Haz3lcore.Id.invalid);
  TutorialsMode.StoreTutorialKey.save(Haz3lcore.Id.invalid);
  let but =
    QuickAndSlow.is_quick_run
      ? [] : [List.hd_exn(TutorialSettings.lessons).id];
  Test_ExportAll.leave_out_lessons(~but, ());
  Option.iter(
    program,
    ~f=n => {
      let text = Int.to_string(n);
      TestStore.save_code_slide("scratch", "Scratchpad 1", text);
      TestStore.save_code_slide(
        "doc",
        List.hd_exn(Init.documentation_drv_slide_names()),
        Int.to_string(n + 1),
      );
    },
  );
  switch (config) {
  | `Broken => HazelDB.kv_save(ConfigurationMode.StoreConfig.key_string, "(")
  | `Empty => ConfigurationMode.StoreConfig.save((0, []))
  | `Edited => Test_SidebarDefaults.small_config(~use_small=true, ())
  | `Default => ()
  };
};

let export_store = () =>
  Export.mk_all(
    ~core_settings=Language.CoreSettings.on,
    ~instructor_mode=false,
    ~log=log_text(),
  )
  |> Test_ExportAll.with_programs;

/* The only new entry is the action that imported this file. */
let before_import = (file, log) =>
  switch (log |> Sexplib.Sexp.of_string |> Log.Entry.s_of_sexp |> List.rev) {
  | [(_, Globals(FinishImportAll(Some(data)))), ...rest]
      when String.equal(data, file) =>
    List.rev(rest) |> Log.Entry.sexp_of_s |> Sexplib.Sexp.to_string
  | _ => QCheck.Test.fail_report("before_import: missing import log entry")
  };

/* Exchange the IDs of a code exercise and a derivation, keeping both
   IDs valid and every saved program readable. */
let wrong_kind = (all: Export.all) => {
  open ExercisesMode.Store;
  let data = all.exercise |> Sexplib.Sexp.of_string |> exercise_export_of_sexp;
  let (code, _) =
    List.find_exn(
      data.exercise_data,
      ~f=
        fun
        | (_, PCode(_)) => true
        | (_, PDerivation(_) | PTheorem(_)) => false,
    );
  let (drv, _) =
    List.find_exn(
      data.exercise_data,
      ~f=
        fun
        | (_, PDerivation(_)) => true
        | (_, PCode(_) | PTheorem(_)) => false,
    );
  let exercise_data =
    List.map(data.exercise_data, ~f=((id, answer)) =>
      (Id.equal(id, code) ? drv : Id.equal(id, drv) ? code : id, answer)
    );
  let exercise =
    {
      ...data,
      exercise_data,
    }
    |> sexp_of_exercise_export
    |> Sexplib.Sexp.to_string;
  Export.to_json({
    ...all,
    exercise,
  })
  |> Yojson.Safe.to_string;
};

/* Import over another store restores every included field. */
let store_round_trip = ((source, destination)) =>
  in_browser(() => {
    set_store(source);
    Log.Entry.save((1., insert("1")));
    let all = export_store();
    check(
      string,
      "store_round_trip: loaded configuration",
      ConfigurationMode.StoreConfig.(serialize(load())),
      all.configuration,
    );
    let file = Export.to_json(all) |> Yojson.Safe.to_string;
    set_store(destination);
    let model = reload();
    refuses(
      model,
      "wrong exercise kind",
      Globals(FinishImportAll(Some(wrong_kind(all)))),
    );
    let _ = apply(model, Globals(FinishImportAll(Some(file))));
    check(string, "store_round_trip: accepted", "", ask_browser("alert"));
    let saved = export_store();
    let restored = {
      ...saved,
      log: before_import(file, saved.log),
    };
    if (!Poly.equal(all, restored)) {
      QCheck.Test.fail_report("store_round_trip: re-export");
    };
    true;
  });

let files_round_trip = n =>
  in_browser(() => {
    let all = Test_LivePage.small_export(Off);
    Editors.StoreMode.save(Scratch);
    let model = apply(reload(), insert(Int.to_string(n)));
    let all = {
      ...all,
      configuration: ConfigurationMode.StoreConfig.export(),
      log: log_text(),
    };
    check(bool, "actions to replay", true, String.length(all.log) > 2);
    let file = Export.to_json(all) |> Yojson.Safe.to_string;
    let (_, slide) = export_action(model, Editors(Scratch(Export)));
    let undone = apply(apply(model, insert("9")), Globals(Undo));
    check(
      bool,
      "nonempty undo and redo",
      true,
      !List.is_empty(undone.current.undo_stack)
      && !List.is_empty(undone.current.redo_stack),
    );
    all_round_trip(all, file);
    log_round_trip(all.log, file);
    slide_round_trip(model, slide);
    refuses_each(undone, slide, file);
    refuses_components(undone, all);
    nested_replay(undone, all, file, slide);
    source_round_trip(model);
    true;
  });

let browser = (name, run) => test_case(name, `Quick, () => in_browser(run));
let quick = (name, run) => test_case(name, `Quick, run);

let tests = (
  "ApiKey",
  QuickAndSlow.law(
    ~quick=1,
    ~count=25,
    "files round trip and a refused import changes nothing",
    QCheck.nat_small,
    files_round_trip,
  )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=25,
      ~slow_cases=stores,
      "import over another store reproduces the exported data",
      QCheck.map(
        n => ((None, `Broken), (Some(n), `Edited)),
        QCheck.nat_small,
      ),
      store_round_trip,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=30,
      "an assistant key is in no export or log and an import keeps the local key",
      keys,
      private_keys,
    )
  @ [
    browser("only the request carries the key", () => {
      let model = reload() |> apply(_, set_key(key));
      check_key("set", Some(key), key_of(model));
      contains("request", ask_browser("headers"), bearer);
      let model = apply(ask_for_key(model), Save);
      let response = Chat.Utils.current_tail(current_chat(model)).content;
      check(string, "/key", "OpenRouter API key: " ++ hint, response);
      check(int, "saved once", 1, occurrences(key, ask_browser("kv")));
    }),
    browser("each request has the key in its header only", () => {
      let api_key = Option.value_exn(ApiKey.of_input(key));
      let payload =
        OpenRouter.Payload.Utils.mk_default(
          ~model_id="invented/model",
          ~messages=[OpenRouter.Message.Utils.mk_user_msg("hello")],
          ~tools=[],
          (),
        );
      let handler = _ => ();
      OpenRouter.Utils.start_chat(~payload, ~key=api_key, ~handler);
      let _ =
        OpenRouter.Utils.start_streaming_chat(
          ~payload,
          ~key=api_key,
          ~on_chunk=_ => (),
          ~on_done=() => (),
        );
      OpenRouter.AvailableLLMs.Utils.get_models(~key=api_key, ~handler);
      OpenRouter.Credits.Utils.get_credits(~key=api_key, ~handler);
      OpenRouter.KeyInfo.Utils.get_key(~key=api_key, ~handler);
      let requests = Yojson.Safe.from_string(ask_browser("requests"));
      open Yojson.Safe.Util;
      let chat = "chat/completions";
      let paths = [chat, chat, "models", "credits", "key"];
      let check_request = (req, path) => {
        let url = member("url", req) |> to_string;
        check(string, path, "https://openrouter.ai/api/v1/" ++ path, url);
        let headers =
          member("headers", req) |> to_list |> List.map(~f=to_string);
        let auth = String.is_prefix(~prefix="Authorization:");
        check(list(string), path, [bearer], List.filter(headers, ~f=auth));
        let copies = occurrences(key, Yojson.Safe.to_string(req));
        check(int, "only in this header", 1, copies);
      };
      List.iter2_exn(to_list(requests), paths, ~f=check_request);
    }),
    quick("reading keys and hints", () => {
      let expect = (label, s, h) =>
        check(string, label, s, ApiKey.hint_to_string(h));
      expect("short", "…", ApiKey.hint_of_text("sk-12345"));
      expect("sexp", hint, ApiKey.hint_of_sexp(Atom(key)));
      expect("json", hint, ApiKey.hint_of_yojson(`String(key)));
      let slot = ApiKey.of_input(key);
      let saved = ApiKey.hint_of_slot(slot) |> ApiKey.yojson_of_hint;
      expect("saved", hint, ApiKey.hint_of_yojson(saved));
      check(
        bool,
        "empty",
        true,
        Option.is_none(ApiKey.slot_of_yojson(`String(key))),
      );
    }),
    browser("no text of the model or an action has the key", () => {
      let action = set_key(key);
      let model = apply(reload(), insert("1")) |> apply(_, action);
      let model = apply(model, insert("2"));
      let settings = model.current.current.globals.settings;
      check(int, "undo entries", 2, List.length(model.current.undo_stack));
      List.iter(model.current.undo_stack, ~f=entry =>
        check_absent(
          "undo",
          Settings.Store.serialize(entry.model.state.globals.settings),
        )
      );
      let json = (where, data) =>
        check_absent(where, Yojson.Safe.to_string(data));
      check_absent("settings", Settings.Store.serialize(settings));
      check_absent("shown settings", Settings.Store.show(settings));
      json("settings json", Settings.Store.yojson_of_t(settings));
      let sexp = Page.Update.sexp_of_t(action);
      check_absent("action", Sexplib.Sexp.to_string(sexp));
      check_absent("shown action", Page.Update.show(action));
      json("action json", Page.Update.yojson_of_t(action));
    }),
    browser("the key survives a reload", () => {
      let _ = reload() |> apply(_, set_key("  " ++ key ++ "\n"));
      let model = reload();
      check_key("after a reload", Some(key), key_of(model));
      /* The autosave writes settings without the key */
      let _ = apply(model, Save);
      check_key("after saving", Some(key), key_of(reload()));
      /* As a replayed log entry reads */
      let model =
        apply(reload(), Globals(SetAgentGlobals(SetApiKey(None))));
      check_key("SetApiKey without a key", Some(key), key_of(model));
    }),
    quick("only a hint in the menu", () => {
      let view = check_menu(ApiKey.of_input(key), [1, 0, 1, 1, 1]);
      let html = H.to_string_html(view);
      check_absent("menu", html);
      contains("which key", html, "Key " ++ hint ++ " is set");
      ignore(check_menu(None, [1, 0, 0, 0, 1]));
    }),
    browser("a removed key is gone, also after a reload", () => {
      let model = reload() |> apply(_, set_key(key));
      check_key("stored", Some(key), HazelDB.kv_get("AGENT_API_KEY"));
      let model = apply(model, Globals(SetAgentGlobals(RemoveApiKey)));
      check_key("removed", None, key_of(model));
      let _ = apply(model, Save);
      check_absent("stored state", ask_browser("kv"));
      check_key("overwritten", Some(""), HazelDB.kv_get("AGENT_API_KEY"));
      check_key("nor after a reload", None, key_of(reload()));
    }),
    browser("crash recovery cannot restore a removed key", () => {
      let before = apply(reload(), set_key(key));
      let model = apply(before, Globals(SetAgentGlobals(RemoveApiKey)));
      let saved = CrashHandling.last_known_good^;
      Exn.protect(
        ~finally=() => CrashHandling.last_known_good := saved,
        ~f=
          () => {
            CrashHandling.last_known_good := Some(before);
            let restored =
              Test_LivePage.update(
                Globals(RestoreLastKnownGood),
                { model: model },
              );
            check_key("after recovery", None, key_of(restored.model));
          },
      );
    }),
    quick("a key removed just before leaving stays removed", () => {
      Test_HazelDB.fresh();
      Exn.protect(
        ~finally=Test_HazelDB.fresh,
        ~f=() => {
          Test_HazelDB.saved("AGENT_API_KEY", key);
          ApiKeyStore.remove();
          HazelDB.kv_journal(() => ());
          /* The tab closed before the write could commit. */
          HazelDB.cache := HazelDB.committed^;
          HazelDB.recover_journal();
          check_key(
            "after reload",
            None,
            Option.map(ApiKeyStore.load(), ~f=ApiKey.reveal),
          );
        },
      );
    }),
    browser("reloading the models saves nothing", () => {
      let model = reload() |> apply(_, set_key(key));
      /* As another tab of this build would */
      ApiKeyStore.save(Option.value_exn(ApiKey.of_input(other_key)));
      let requests = () => occurrences(bearer, ask_browser("headers"));
      let before = requests();
      let _ = apply(model, Globals(SetAgentGlobals(ReloadModels)));
      check(int, "one more request", before + 1, requests());
      check_key("the newer key stays", Some(other_key), key_of(reload()));
    }),
    quick("a refusal stays with the field", () => {
      module Js = Js_of_ocaml.Js;
      let field =
        Js.Unsafe.eval_string(
          {|({tagName:"INPUT", value:"one two", select() {}, setAttribute(name, to) {this[name] = to}})|},
        );
      let alert = Js.Unsafe.obj([||]);
      let find =
        Js.wrap_callback(id =>
          switch (Js.to_string(id)) {
          | "agent-api-key-input" => field
          | "agent-api-key-error" => alert
          | _ => Js.null
          }
        );
      FakePage.with_props(
        FakePage.document(),
        [("getElementById", Js.Unsafe.inject(find))],
        () => {
          let view = menu(ApiKey.of_input(key));
          let message = () =>
            Js.to_string(Js.Unsafe.get(alert, "textContent"));
          let invalid = () =>
            Js.to_string(Js.Unsafe.get(field, "aria-invalid"));
          click(view, "[data-testid=update-api-key-btn]");
          contains("invalid input", message(), "space");
          check(string, "and is marked as invalid", "true", invalid());
          Js.Unsafe.set(field, "value", Js.string("new"));
          view
          |> H.select_first_exn(~selector="#agent-api-key-input")
          |> H.trigger(
               ~event_name="oninput",
               ~extra_fields=[("target", Js.Unsafe.inject(field))],
             );
          check(string, "typing clears the message", "", message());
          check(string, "and the mark", "false", invalid());
          let html = H.to_string_html(menu(ApiKey.of_input(key)));
          check(
            int,
            "no stale error",
            0,
            occurrences("Key not saved", html),
          );
        },
      );
    }),
    browser("an unreadable slide is dropped", () => {
      HazelDB.kv_save("scratch:broken", "(");
      check(
        bool,
        "no stored slide",
        true,
        Option.is_none(
          ScratchMode.Persist.load_slide_kind("scratch", "broken"),
        ),
      );
    }),
    browser("the first start drops assistant data once", () => {
      Test_HazelDB.fake_storage();
      Settings.Store.save({
        ...Settings.Model.init,
        captions: false,
        agent_globals: {
          ...Settings.Model.init.agent_globals,
          model_filter: key,
        },
      });
      HazelDB.kv_save("scratch:A:agent", key);
      HazelDB.kv_save(
        "doc:B",
        "(CodePersist((editor())(agent " ++ key ++ ")))",
      );
      HazelDB.kv_save("TUTORIALtest", "work");
      HazelDB.log_add("1", key);
      let journal = HazelDB.previous_prefix;
      let pending = (name, data) =>
        Test_HazelDB.set_item(
          journal ++ name,
          HazelDB.journal_entry(~base=None, data),
        );
      pending("scratch:C", "pending");
      pending("doc:B:agent", key);
      ignore(ask_browser("beforeUpgrade"));
      let _ = reload();
      check_absent("no old assistant data", ask_browser("kv"));
      let kept = (name, data) =>
        check_key(name, Some(data), HazelDB.kv_get(name));
      check(bool, "captions", false, Settings.Store.load().captions);
      kept("TUTORIALtest", "work");
      kept("scratch:C", "pending");
      kept("doc:B", "(CodePersist((editor())))");
      check(string, "old log gone", "", ask_browser("log"));
      let entry = Test_HazelDB.get_item(journal ++ "doc:B:agent");
      check_key("journal", None, entry);
      HazelDB.log_add("2", "new");
      HazelDB.kv_save("scratch:A:agent", "new");
      let _ = reload();
      check(string, "new log", "new", ask_browser("log"));
      kept("scratch:A:agent", "new");
    }),
    browser("export without a log needs confirmation after an upgrade", () => {
      let _ = reload();
      HazelDB.log_add("123", "(123 Start)");
      check(string, "available", "((123 Start))", log_text());
      ignore(ask_browser("retire"));
      Log.get_and(_ => fail("exported after cancellation"));
      contains("warns", ask_browser("alert"), "without it");
      ignore(ask_browser("accept"));
      check(string, "confirmed export", "()", log_text());
    }),
    browser("counting the log does not read it", () => {
      List.iter(["a", "b", "c"], ~f=HazelDB.log_add("1700000000000"));
      Log.sync_count();
      check(int, "entries", 3, LogCount.get());
      check(string, "log reads", "0", ask_browser("log_reads"));
    }),
    quick("what can be a key", () => {
      let read = text =>
        switch (ApiKey.read_input(text)) {
        | Blank => "blank"
        | Key(key) => "key " ++ ApiKey.reveal(key)
        | Refused(refusal) => ApiKey.show_refusal(refusal)
        };
      let check_read = (what, expected, text) =>
        check(string, what, expected, read(text));
      check_read("trimmed", "key " ++ key, " " ++ key ++ "\n");
      check_read("blank", "blank", "  ");
      check_read("a line break inside", "HasSpace", "sk-or\nv1");
      check_read("an accent", "HasUnusableCharacter", "sk-or-v1-café");
      check_read("a control", "HasUnusableCharacter", "sk-or\001v1");
    }),
  ],
);
