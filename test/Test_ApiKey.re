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
  var before = { indexedDB: globalThis.indexedDB, XMLHttpRequest: globalThis.XMLHttpRequest };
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
      add: function (v, k) { log.push(v); return request(k); },
      delete: function (k) { delete kv[k]; return request(null); },
      put: function (v, k) { kv[k] = v; return request(k); },
      clear: function () { if (is_log) log = []; else kv = {}; return request(null); },
      getAll: function () { reads++; return request(log.slice()); },
      count: function () { return request(log.length); },
      openCursor: cursor
    };
  }
  var version = 2;
  var db = {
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

/* Runs an action, and those it schedules */
let rec apply = (model: Logged.Model.t, action): Logged.Model.t => {
  let scheduled = ref([]);
  let updated =
    Logged.Update.update(
      ~import_log=Log.import,
      ~get_log_and=Log.get_and,
      ~schedule_action=a => scheduled := [a, ...scheduled^],
      action,
      model,
    );
  List.fold(List.rev(scheduled^), ~init=updated.model, ~f=apply);
};

let reload = (): Logged.Model.t => {
  Test_HazelDB.forget_memory();
  let model = ref(None);
  HazelDB.kv_load_all(() => model := Some(Logged.Model.load()));
  Option.value_exn(model^);
};

let set_key = (text: string): Page.Update.t =>
  Globals(SetAgentGlobals(SetApiKey(ApiKey.of_input(text))));
let insert = (text: string): Page.Update.t =>
  Globals(ActiveEditor(Insert(text)));

let key_of = (model: Logged.Model.t): option(string) =>
  Option.map(
    model.current.current.globals.settings.agent_globals.api_key,
    ~f=ApiKey.reveal,
  );

let check_key = check(option(string));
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

let current_agent = (model: Logged.Model.t): Agent.Model.t =>
  switch (model.current.current.editors) {
  | Scratch(m) =>
    switch (List.nth_exn(m.scratchpads, m.current).kind) {
    | Code({ agent, _ }) => agent
    | Drv(_) => fail("the scratchpad should hold code")
    }
  | Documentation(_)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => fail("should be in Scratch mode")
  };

let current_chat = model => {
  let system = current_agent(model).chat_system;
  ChatSystem.Utils.find_chat(system.current, system);
};

/* A scratchpad with a chat in which /key was used */
let ask_for_key = (model: Logged.Model.t): Logged.Model.t => {
  let model = apply(model, Editors(SwitchMode(Scratch)));
  let id = current_chat(model).id;
  apply(model, Editors(Scratch(AgentAction(RunSlashCommandShowKey(id)))));
};

let hint = "…7Q2x";

/* === The settings menu === */

module H = Virtual_dom_test_helpers.Node_helpers;

/* The menu as rendered, with `key` set if there is one */
let menu = (api_key: ApiKey.slot): H.t => {
  let settings = Settings.Model.init;
  let globals =
    Globals.Model.init(
      ~settings={
        ...settings,
        agent_globals: {
          ...settings.agent_globals,
          api_key,
        },
      },
      (),
    );
  AgentMainMenuView.view(~globals, ~signal=_ => Ui_effect.Ignore)
  |> H.unsafe_convert_exn;
};

/* How many elements match each of the selectors */
let count = (view: H.t, selectors: list(string)): list(int) =>
  List.map(selectors, ~f=selector => List.length(H.select(view, ~selector)));
let menu_parts = [
  "[data-testid=\"remove-api-key-btn\"]",
  "[data-testid=\"reload-models-btn\"]",
  "output[role=alert]",
];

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
  |> H.select_first_exn(~selector="[title=\"Export Messages (JSON)\"]")
  |> H.trigger(
       ~event_name="onclick",
       ~extra_fields=[
         (
           "stopPropagation",
           Js_of_ocaml.Js.(Unsafe.inject(wrap_callback(() => ()))),
         ),
       ],
     );
  download();
};

let export_action = (model, action) => {
  let _ = apply(model, action);
  download();
};

let files_and_logs = model => {
  let chat = export_chat(model);
  let scratch = export_action(model, Editors(Scratch(Export)));
  let source = export_action(model, Globals(ExportForInit));
  let log_control = submission(model);
  let docs = apply(model, Editors(SwitchMode(Documentation)));
  let doc = export_action(docs, Editors(Scratch(Export)));
  Test_SidebarDefaults.small_config(~use_small=true, ());
  let config = apply(docs, Editors(SwitchMode(Config)));
  let config_source = export_action(config, Globals(ExportForInit));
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
    ("chat", chat),
    ("scratchpad", scratch),
    ("source", source),
    ("documentation", doc),
    ("configuration", config_source),
    ("Log Control", log_control),
    ("exercise", exercise(ExportSubmission)),
    ("exercise module", exercise(ExportModule)),
    ("exercise transition", exercise(ExportTransitionary)),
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

let private_keys = ((local, imported)) => {
  let file =
    in_browser(() => {
      let all = Test_LivePage.small_export(Off);
      let sender = reload() |> apply(_, set_key(imported)) |> ask_for_key;
      Page.Store.save(sender.current.current);
      Export.yojson_of_all({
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
    })
    |> Keyless.File.of_string;
  in_browser(() => {
    let model = reload() |> apply(_, set_key(local));
    check(
      string,
      "setting a key writes no log entry",
      "",
      ask_browser("log"),
    );
    let model = apply(model, Globals(FinishImportAll(Some(file))));
    import_keeps_key(~local, model);
    let model = apply(ask_for_key(model), insert("1"));
    let files = files_and_logs(model);
    no_key_in_exports(~local, ~imported, files);
    let (_, chat) = List.Assoc.find_exn(files, "chat", ~equal=String.equal);
    check(
      int,
      "both /key messages were exported",
      2,
      List.length(
        String.substr_index_all(
          chat,
          ~pattern="OpenRouter API key: ",
          ~may_overlap=false,
        ),
      ),
    );
    import_keeps_key(~local, reload());
    true;
  });
};

let tests = (
  "ApiKey",
  QuickAndSlow.law(
    ~quick=2,
    ~count=30,
    "an assistant key is in no export or log and an import keeps the local key",
    keys,
    private_keys,
  )
  @ [
    test_case("only the request carries the key", `Quick, () =>
      in_browser(() => {
        let model = reload() |> apply(_, set_key(key));
        check_key("set", Some(key), key_of(model));
        check(
          bool,
          "in the request header",
          true,
          String.is_substring(
            ask_browser("headers"),
            ~substring="Authorization: Bearer " ++ key,
          ),
        );
        let model = apply(ask_for_key(model), insert("1"));
        let model = apply(model, Save);
        check(
          string,
          "/key shows the end of the key",
          "OpenRouter API key: …7Q2x",
          Chat.Utils.current_tail(current_chat(model)).content,
        );

        check(
          int,
          "saved once, in its own entry",
          1,
          List.length(
            String.substr_index_all(
              ask_browser("kv"),
              ~may_overlap=false,
              ~pattern=key,
            ),
          ),
        );
      })
    ),
    test_case("each request has the key in its header only", `Quick, () =>
      in_browser(() => {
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
        let requests =
          ask_browser("requests")
          |> Yojson.Safe.from_string
          |> Yojson.Safe.Util.to_list;
        let field = (name, request) =>
          Yojson.Safe.Util.member(name, request);
        check(
          list(string),
          "where to",
          List.map(
            [
              "chat/completions",
              "chat/completions",
              "models",
              "credits",
              "key",
            ],
            ~f=path =>
            "https://openrouter.ai/api/v1/" ++ path
          ),
          List.map(requests, ~f=request =>
            field("url", request) |> Yojson.Safe.Util.to_string
          ),
        );
        List.iter(
          requests,
          ~f=request => {
            let (authorization, others) =
              field("headers", request)
              |> Yojson.Safe.Util.to_list
              |> List.map(~f=Yojson.Safe.Util.to_string)
              |> List.partition_tf(
                   ~f=String.is_prefix(~prefix="Authorization:"),
                 );
            check(
              list(string),
              "authorization",
              ["Authorization: Bearer " ++ key],
              authorization,
            );
            check_absent("other headers", String.concat(others));
            check_absent(
              "body",
              field("body", request) |> Yojson.Safe.Util.to_string,
            );
          },
        );
      })
    ),
    test_case(
      "what is read back as a key or a hint",
      `Quick,
      () => {
        let shown = ApiKey.hint_to_string;
        check(
          string,
          "nothing of a short one",
          "…",
          shown(ApiKey.hint_of_text("sk-12345")),
        );
        /* As imported text that has a whole key where a hint belongs */
        check(
          string,
          "a key read as a hint, sexp",
          hint,
          shown(ApiKey.hint_of_sexp(Atom(key))),
        );
        check(
          string,
          "a key read as a hint, json",
          hint,
          shown(ApiKey.hint_of_yojson(`String(key))),
        );
        check(
          string,
          "a saved hint reads as itself",
          hint,
          ApiKey.hint_of_text(key)
          |> ApiKey.yojson_of_hint
          |> ApiKey.hint_of_yojson
          |> shown,
        );
        check(
          bool,
          "json sets no key",
          true,
          Option.is_none(ApiKey.slot_of_yojson(`String(key))),
        );
        let slot = ApiKey.of_input(key);
        check_absent(
          "shown and written",
          ApiKey.show_slot(slot)
          ++ Yojson.Safe.to_string(ApiKey.yojson_of_slot(slot)),
        );
      },
    ),
    test_case("no text of the model or an action has the key", `Quick, () =>
      in_browser(() => {
        let action = set_key(key);
        let model = apply(reload(), insert("1")) |> apply(_, action);
        let model = apply(model, insert("2"));
        let settings = model.current.current.globals.settings;
        check(int, "undo entries", 2, List.length(model.current.undo_stack));
        /* Only their settings: an editor has no text form */
        let undo_entries =
          List.map(model.current.undo_stack, ~f=entry =>
            Settings.Store.serialize(entry.model.state.globals.settings)
          );
        [
          ("undo entries", String.concat(undo_entries)),
          ("settings, sexp", Settings.Store.serialize(settings)),
          ("settings, shown", Settings.Store.show(settings)),
          (
            "settings, json",
            Settings.Store.yojson_of_t(settings) |> Yojson.Safe.to_string,
          ),
          (
            "action, sexp",
            Page.Update.sexp_of_t(action) |> Sexplib.Sexp.to_string,
          ),
          ("action, shown", Page.Update.show(action)),
          (
            "action, json",
            Page.Update.yojson_of_t(action) |> Yojson.Safe.to_string,
          ),
        ]
        |> List.iter(~f=((what, text)) => check_absent(what, text));
      })
    ),
    test_case("the key survives a reload", `Quick, () =>
      in_browser(() => {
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
      })
    ),
    test_case(
      "the menu shows which key is set, not the key",
      `Quick,
      () => {
        let view = menu(ApiKey.of_input(key));
        let html = H.to_string_html(view);
        check_absent("menu", html);
        check(
          bool,
          "says which key is set",
          true,
          String.is_substring(html, ~substring="Key " ++ hint ++ " is set"),
        );
        /* Nothing renders into the field, so no render wipes what is typed */
        check(
          list(int),
          "the field has no value",
          [1, 0],
          count(
            view,
            ["#agent-api-key-input", "input[value]#agent-api-key-input"],
          ),
        );
        check(
          list(int),
          "buttons and alert",
          [1, 1, 1],
          count(view, menu_parts),
        );
        check(
          list(int),
          "without a key",
          [0, 0, 1],
          count(menu(None), menu_parts),
        );
      },
    ),
    test_case("a removed key is gone, also after a reload", `Quick, () =>
      in_browser(() => {
        let model = reload() |> apply(_, set_key(key));
        check(
          bool,
          "stored",
          true,
          String.is_substring(ask_browser("kv"), ~substring=key),
        );
        let model = apply(model, Globals(SetAgentGlobals(RemoveApiKey)));
        check_key("removed", None, key_of(model));
        let _ = apply(model, Save);
        check_absent("stored state", ask_browser("kv"));
        check(
          option(string),
          "the old value was overwritten",
          Some(""),
          HazelDB.kv_get("AGENT_API_KEY"),
        );
        check_key("nor after a reload", None, key_of(reload()));
      })
    ),
    test_case("crash recovery cannot restore a removed key", `Quick, () =>
      in_browser(() => {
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
      })
    ),
    test_case(
      "a key removed just before leaving stays removed",
      `Quick,
      () => {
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
      },
    ),
    test_case("reloading the models saves nothing", `Quick, () =>
      in_browser(() => {
        let model = reload() |> apply(_, set_key(key));
        /* As another tab of this build would */
        ApiKeyStore.save(Option.value_exn(ApiKey.of_input(other_key)));
        let requests = () =>
          List.length(
            String.substr_index_all(
              ask_browser("headers"),
              ~may_overlap=false,
              ~pattern="Authorization: Bearer " ++ key,
            ),
          );
        let before = requests();
        let _ = apply(model, Globals(SetAgentGlobals(ReloadModels)));
        check(int, "one more request", before + 1, requests());
        check_key("the newer key stays", Some(other_key), key_of(reload()));
      })
    ),
    test_case(
      "a refusal stays with the field",
      `Quick,
      () => {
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
            view
            |> H.select_first_exn(
                 ~selector="[data-testid=update-api-key-btn]",
               )
            |> H.trigger(
                 ~event_name="onclick",
                 ~extra_fields=[
                   (
                     "stopPropagation",
                     Js.Unsafe.inject(Js.wrap_callback(() => ())),
                   ),
                 ],
               );
            check(
              bool,
              "the field explains the space",
              true,
              String.is_substring(message(), ~substring="space"),
            );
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
            check(
              bool,
              "no error on reopening",
              false,
              String.is_substring(
                H.to_string_html(menu(ApiKey.of_input(key))),
                ~substring="Key not saved",
              ),
            );
          },
        );
      },
    ),
    test_case("the first start drops assistant data once", `Quick, () =>
      in_browser(() => {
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
        let journal =
          String.substr_replace_first(
            HazelDB.journal_prefix,
            ~pattern="hazel-pending:",
            ~with_="hazel-unsaved:",
          );
        let pending = name =>
          Test_HazelDB.set_item(
            journal ++ name,
            HazelDB.journal_entry(~base=None, name),
          );
        pending("scratch:C");
        Test_HazelDB.set_item(
          journal ++ "doc:B:agent",
          HazelDB.journal_entry(~base=None, key),
        );
        ignore(ask_browser("beforeUpgrade"));
        let _ = reload();
        check_absent("no old assistant data", ask_browser("kv"));
        check(
          bool,
          "other preferences",
          false,
          Settings.Store.load().captions,
        );
        check(
          option(string),
          "exercise",
          Some("work"),
          HazelDB.kv_get("TUTORIALtest"),
        );
        check(
          option(string),
          "pending edit",
          Some("scratch:C"),
          HazelDB.kv_get("scratch:C"),
        );
        check(
          bool,
          "editor",
          true,
          Option.is_some(ScratchMode.Persist.load_slide_kind("doc", "B")),
        );
        check(string, "old log gone", "", ask_browser("log"));
        check(
          option(string),
          "journal gone",
          None,
          Test_HazelDB.get_item(journal ++ "doc:B:agent"),
        );
        HazelDB.log_add("2", "new");
        HazelDB.kv_save("scratch:A:agent", "new");
        let _ = reload();
        check(string, "new log", "new", ask_browser("log"));
        check(
          option(string),
          "new chat",
          Some("new"),
          HazelDB.kv_get("scratch:A:agent"),
        );
      })
    ),
    test_case("counting the log does not read it", `Quick, () =>
      in_browser(() => {
        List.iter(["a", "b", "c"], ~f=HazelDB.log_add("1700000000000"));
        Log.sync_count();
        check(int, "entries", 3, LogCount.get());
        check(
          string,
          "reads of the whole log",
          "0",
          ask_browser("log_reads"),
        );
      })
    ),
    test_case(
      "what can be a key",
      `Quick,
      () => {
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
      },
    ),
  ],
);
