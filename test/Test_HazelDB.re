open Alcotest;
open Web;

/* HazelDB names its IndexedDB database after the git branch the build came
   from, keeping dev and branchless builds on the original name. */
let name_tests =
  [
    ("dev keeps the original name", "dev", "hazel"),
    ("a build outside a git checkout", "unknown", "hazel"),
    ("a detached HEAD", "HEAD", "hazel"),
    (
      "a feature branch",
      "fix/read-only-streaming-eval",
      "hazel:fix/read-only-streaming-eval",
    ),
    ("a branch named like a default", "main", "hazel:main"),
  ]
  |> List.map(~f=((name, branch, expected)) =>
       test_case(name, `Quick, () =>
         check(string, branch, expected, HazelDB.db_name_for_branch(branch))
       )
     );

/* The unload journal lives in localStorage, shared by every build on the
   same origin. Node has none, so install a minimal fake whose setItem can
   be made to fail (a full quota). */
let fake_storage = () =>
  ignore(
    Js_of_ocaml.Js.Unsafe.eval_string(
      {|
      (function () {
        var items = {};
        globalThis.__fail_set = false;
        Object.defineProperty(globalThis, "localStorage", { configurable: true, writable: true, value: {
          get length() { return Object.keys(items).length; },
          key: function (i) { var k = Object.keys(items)[i]; return k === undefined ? null : k; },
          getItem: function (k) { return k in items ? items[k] : null; },
          setItem: function (k, v) { if (globalThis.__fail_set) throw new Error("quota"); items[k] = v; },
          removeItem: function (k) { delete items[k]; },
          clear: function () { items = {}; },
        } });
      })()
      |},
    ),
  );

/* The journal tests share HazelDB's global state, so each starts from a
   fresh one: a test that fails midway (say between kv_clear and
   kv_cleared, leaving every key unsettled) can't fail the ones after it. */
let fresh = () => {
  fake_storage();
  HazelDB.reset_status_for_tests();
  HazelDB.cache := Util.Maps.StringMap.empty;
  HazelDB.committed := Util.Maps.StringMap.empty;
  HazelDB.pending := Util.Maps.StringMap.empty;
  HazelDB.pending_clears := 0;
  HazelDB.journaled := Util.Maps.StringMap.empty;
  HazelDB.journaling := false;
  HazelDB.saves_suspended := false;
};

/* (This test library has no js_of_ocaml ppx, so no `##`.) */
let storage = () =>
  Js_of_ocaml.Js.Unsafe.get(Js_of_ocaml.Js.Unsafe.global, "localStorage");

let get_item = (k: string): option(string) =>
  Js_of_ocaml.Js.Opt.to_option(
    Js_of_ocaml.Js.Unsafe.meth_call(
      storage(),
      "getItem",
      [|Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(k))|],
    ),
  )
  |> Option.map(~f=Js_of_ocaml.Js.to_string);

let set_item = (k: string, v: string): unit =>
  Js_of_ocaml.Js.Unsafe.meth_call(
    storage(),
    "setItem",
    [|
      Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(k)),
      Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(v)),
    |],
  );

/* Storage blocked: reading window.localStorage throws */
let blocked_storage = () =>
  ignore(
    Js_of_ocaml.Js.Unsafe.eval_string(
      {|
      Object.defineProperty(globalThis, "localStorage", {
        configurable: true,
        get: function () { throw new Error("SecurityError"); },
      })
      |},
    ),
  );

let set_fail = (b: bool): unit =>
  Js_of_ocaml.Js.Unsafe.set(
    Js_of_ocaml.Js.Unsafe.global,
    "__fail_set",
    Js_of_ocaml.Js.bool(b),
  );

/* A save whose write commits. Node has no IndexedDB, so the commit is
   simulated. */
let saved = (k: string, v: string): unit => {
  HazelDB.kv_save(k, v);
  HazelDB.kv_committed(k, v);
};

let journal_tests = [
  test_case(
    "journal keys are scoped to this build's database",
    `Quick,
    () => {
      fresh();
      HazelDB.kv_journal(() => HazelDB.kv_save("scoped", "v1"));
      check(
        option(string),
        "scoped entry",
        Some(HazelDB.journal_entry(~base=None, "v1")),
        get_item(HazelDB.journal_prefix ++ "scoped"),
      );
      check(
        option(string),
        "no unscoped entry",
        None,
        get_item("hazel-unsaved:scoped"),
      );
    },
  ),
  test_case(
    "recovery replays only this build's entries",
    `Quick,
    () => {
      fresh();
      set_item(
        HazelDB.journal_prefix ++ "mine",
        HazelDB.journal_entry(~base=None, "ours"),
      );
      set_item("hazel-unsaved:hazel:other/branch theirs", "foreign");
      set_item("hazel-unsaved:SENTINEL", "legacy-unscoped");
      HazelDB.recover_journal();
      check(option(string), "own", Some("ours"), HazelDB.kv_get("mine"));
      HazelDB.kv_committed("mine", "ours");
      check(
        option(string),
        "consumed",
        None,
        get_item(HazelDB.journal_prefix ++ "mine"),
      );
      check(
        option(string),
        "foreign not replayed",
        None,
        HazelDB.kv_get("theirs"),
      );
      check(
        option(string),
        "SENTINEL not replayed",
        None,
        HazelDB.kv_get("SENTINEL"),
      );
      check(
        option(string),
        "foreign left in place",
        Some("foreign"),
        get_item("hazel-unsaved:hazel:other/branch theirs"),
      );
    },
  ),
  test_case(
    "a journaled edit is replayed over the value it was based on",
    `Quick,
    () => {
      fresh();
      saved("reload", "v1");
      HazelDB.kv_journal(() => HazelDB.kv_save("reload", "v2"));
      /* next load: the database still holds v1 */
      HazelDB.recover_journal();
      check(
        option(string),
        "replayed",
        Some("v2"),
        HazelDB.kv_get("reload"),
      );
    },
  ),
  test_case(
    "a journaled edit is not replayed over another tab's newer save",
    `Quick,
    () => {
      fresh();
      saved("tabs", "v1");
      /* tab A is hidden with an unsaved edit over v1 */
      HazelDB.kv_journal(() => HazelDB.kv_save("tabs", "a"));
      let entry_a = get_item(HazelDB.journal_prefix ++ "tabs");
      /* tab B saves v2; A's entry stays in the shared localStorage */
      saved("tabs", "v2");
      Option.iter(entry_a, ~f=set_item(HazelDB.journal_prefix ++ "tabs"));
      /* next load: the database holds v2 */
      HazelDB.recover_journal();
      check(
        option(string),
        "B's save kept",
        Some("v2"),
        HazelDB.kv_get("tabs"),
      );
      check(
        option(string),
        "A's entry consumed",
        None,
        get_item(HazelDB.journal_prefix ++ "tabs"),
      );
    },
  ),
  test_case(
    "an edit journaled after a lost autosave is replayed",
    `Quick,
    () => {
      fresh();
      saved("lost", "v1");
      /* the autosave of v2 never commits */
      HazelDB.kv_save("lost", "v2");
      HazelDB.kv_journal(() => HazelDB.kv_save("lost", "v3"));
      /* next load: the database still holds v1 */
      HazelDB.recover_journal();
      check(
        option(string),
        "replayed",
        Some("v3"),
        HazelDB.kv_get("lost"),
      );
    },
  ),
  test_case(
    "a value whose autosave is pending is journaled",
    `Quick,
    () => {
      fresh();
      saved("pending", "v1");
      HazelDB.kv_save("pending", "v2");
      HazelDB.kv_journal(() => HazelDB.kv_save("pending", "v2"));
      check(
        option(string),
        "journaled over the committed value",
        Some(HazelDB.journal_entry(~base=Some("v1"), "v2")),
        get_item(HazelDB.journal_prefix ++ "pending"),
      );
    },
  ),
  test_case(
    "a pending write is journaled though the leave does not save its key",
    `Quick,
    () => {
      fresh();
      saved("left", "v1");
      /* a slide just left; the leave saves the one now on screen */
      HazelDB.kv_save("left", "v2");
      HazelDB.kv_journal(() => HazelDB.kv_save("on-screen", "v1"));
      check(
        option(string),
        "journaled",
        Some(HazelDB.journal_entry(~base=Some("v1"), "v2")),
        get_item(HazelDB.journal_prefix ++ "left"),
      );
    },
  ),
  test_case(
    "an autosave committing after a leave rebases the entry",
    `Quick,
    () => {
      fresh();
      saved("late", "v1");
      HazelDB.kv_save("late", "v2");
      HazelDB.kv_journal(() => HazelDB.kv_save("late", "v3"));
      HazelDB.kv_committed("late", "v2");
      /* next load: the database holds v2 */
      HazelDB.recover_journal();
      check(
        option(string),
        "replayed",
        Some("v3"),
        HazelDB.kv_get("late"),
      );
    },
  ),
  test_case(
    "an autosave committing the journaled value drops the entry",
    `Quick,
    () => {
      fresh();
      saved("caught-up", "v1");
      HazelDB.kv_save("caught-up", "v2");
      HazelDB.kv_journal(() => HazelDB.kv_save("caught-up", "v2"));
      HazelDB.kv_committed("caught-up", "v2");
      check(
        option(string),
        "dropped",
        None,
        get_item(HazelDB.journal_prefix ++ "caught-up"),
      );
    },
  ),
  test_case(
    "an entry is kept while a later write of its key is pending",
    `Quick,
    () => {
      fresh();
      saved("overlap", "v1");
      HazelDB.kv_save("overlap", "v2");
      HazelDB.kv_save("overlap", "v3");
      /* the user reverts to v2 and leaves */
      HazelDB.kv_journal(() => HazelDB.kv_save("overlap", "v2"));
      HazelDB.kv_committed("overlap", "v2");
      HazelDB.kv_committed("overlap", "v3");
      /* next load: the database holds v3 */
      HazelDB.recover_journal();
      check(
        option(string),
        "replayed",
        Some("v2"),
        HazelDB.kv_get("overlap"),
      );
    },
  ),
  test_case(
    "a value whose pending writes round-trip is journaled",
    `Quick,
    () => {
      fresh();
      saved("round-trip", "v1");
      HazelDB.kv_save("round-trip", "v2");
      HazelDB.kv_save("round-trip", "v1");
      HazelDB.kv_journal(() => HazelDB.kv_save("round-trip", "v1"));
      /* v2 commits; the write of v1 is lost */
      HazelDB.kv_committed("round-trip", "v2");
      check(
        option(string),
        "to replay over v2",
        Some(HazelDB.journal_entry(~base=Some("v2"), "v1")),
        get_item(HazelDB.journal_prefix ++ "round-trip"),
      );
    },
  ),
  test_case(
    "a value saved again just after a pending clear is journaled",
    `Quick,
    () => {
      fresh();
      saved("re-saved", "v1");
      /* as in Editors.Store.reset */
      HazelDB.kv_clear();
      HazelDB.kv_save("re-saved", "v1");
      HazelDB.kv_journal(() => HazelDB.kv_save("re-saved", "v1"));
      /* the clear commits; the write of v1 is lost */
      HazelDB.kv_cleared();
      check(
        option(string),
        "to replay into the empty store",
        Some(HazelDB.journal_entry(~base=None, "v1")),
        get_item(HazelDB.journal_prefix ++ "re-saved"),
      );
    },
  ),
  test_case(
    "a replayed entry is kept until its write commits",
    `Quick,
    () => {
      fresh();
      saved("recovered", "v1");
      HazelDB.kv_journal(() => HazelDB.kv_save("recovered", "v2"));
      let entry = get_item(HazelDB.journal_prefix ++ "recovered");
      HazelDB.recover_journal();
      /* a reload now would replay it again */
      check(
        option(string),
        "kept",
        entry,
        get_item(HazelDB.journal_prefix ++ "recovered"),
      );
      HazelDB.kv_committed("recovered", "v2");
      check(
        option(string),
        "dropped once committed",
        None,
        get_item(HazelDB.journal_prefix ++ "recovered"),
      );
    },
  ),
  test_case(
    "clearing the store drops pending journal entries",
    `Quick,
    () => {
      fresh();
      HazelDB.kv_journal(() => HazelDB.kv_save("reset", "v1"));
      /* another tab's entry */
      set_item(
        HazelDB.journal_prefix ++ "other",
        HazelDB.journal_entry(~base=None, "v1"),
      );
      HazelDB.kv_clear();
      HazelDB.kv_cleared();
      HazelDB.recover_journal();
      check(option(string), "own", None, HazelDB.kv_get("reset"));
      check(option(string), "other tab's", None, HazelDB.kv_get("other"));
    },
  ),
  test_case(
    "an edit journaled while a clear is pending is replayed after it",
    `Quick,
    () => {
      fresh();
      saved("mid-clear", "v1");
      HazelDB.kv_clear();
      HazelDB.kv_journal(() => HazelDB.kv_save("mid-clear", "v2"));
      HazelDB.kv_cleared();
      /* next load: the database is empty */
      HazelDB.recover_journal();
      check(
        option(string),
        "replayed",
        Some("v2"),
        HazelDB.kv_get("mid-clear"),
      );
    },
  ),
  test_case(
    "a journal write that fails drops the older journaled value",
    `Quick,
    () => {
      fresh();
      HazelDB.kv_journal(() => HazelDB.kv_save("quota", "old"));
      check(
        option(string),
        "old journaled",
        Some(HazelDB.journal_entry(~base=None, "old")),
        get_item(HazelDB.journal_prefix ++ "quota"),
      );
      set_fail(true);
      HazelDB.kv_journal(() => HazelDB.kv_save("quota", "new"));
      set_fail(false);
      check(
        option(string),
        "old value gone",
        None,
        get_item(HazelDB.journal_prefix ++ "quota"),
      );
    },
  ),
  test_case(
    "a normal save drops the key's journal entry",
    `Quick,
    () => {
      fresh();
      HazelDB.kv_journal(() => HazelDB.kv_save("autosaved", "v1"));
      HazelDB.kv_save("autosaved", "v1");
      check(
        option(string),
        "dropped",
        None,
        get_item(HazelDB.journal_prefix ++ "autosaved"),
      );
    },
  ),
  test_case(
    "an unchanged value is not journaled",
    `Quick,
    () => {
      fresh();
      saved("same", "v1");
      HazelDB.kv_journal(() => HazelDB.kv_save("same", "v1"));
      check(
        option(string),
        "nothing journaled",
        None,
        get_item(HazelDB.journal_prefix ++ "same"),
      );
    },
  ),
  test_case(
    "a value reverted before the next autosave drops its entry",
    `Quick,
    () => {
      fresh();
      saved("undo", "v1");
      /* leave with an edit, come back, undo it, leave again */
      HazelDB.kv_journal(() => HazelDB.kv_save("undo", "v2"));
      HazelDB.kv_journal(() => HazelDB.kv_save("undo", "v1"));
      check(
        option(string),
        "stale edit not left to replay",
        None,
        get_item(HazelDB.journal_prefix ++ "undo"),
      );
      HazelDB.recover_journal();
      check(
        option(string),
        "saved value",
        Some("v1"),
        HazelDB.kv_get("undo"),
      );
    },
  ),
  test_case(
    "blocked storage turns journaling off instead of raising",
    `Quick,
    () => {
      fresh();
      blocked_storage();
      Fun.protect(
        ~finally=fake_storage,
        () => {
          HazelDB.kv_journal(() => HazelDB.kv_save("blocked", "v1"));
          HazelDB.recover_journal();
        },
      );
      check(option(string), "not saved", None, HazelDB.kv_get("blocked"));
    },
  ),
  test_case(
    "no saves after clear_all, which precedes a reload",
    `Quick,
    () => {
      fresh();
      /* clear_all suspends saves for good (the page reloads next) and its
         clear never settles without IndexedDB, so restore a fresh state
         afterwards for any later suite that saves through HazelDB. */
      Fun.protect(
        ~finally=fresh,
        () => {
          HazelDB.clear_all();
          HazelDB.kv_save("cleared", "v1");
          HazelDB.kv_journal(() => HazelDB.kv_save("cleared", "v2"));
          check(
            option(string),
            "not saved",
            None,
            HazelDB.kv_get("cleared"),
          );
          check(
            option(string),
            "not journaled",
            None,
            get_item(HazelDB.journal_prefix ++ "cleared"),
          );
        },
      );
    },
  ),
];

/* A refused open still hands the page its recoverable work, once. */
let open_failed = () => {
  fresh();
  let key = "offline";
  set_item(
    HazelDB.journal_prefix ++ key,
    HazelDB.journal_entry(~base=None, "edit"),
  );
  let unreconciled = HazelDB.journal_entry(~base=Some("old"), "pending");
  set_item(HazelDB.journal_prefix ++ "other", unreconciled);
  let calls = ref(0);
  let js = code => ignore(Js_of_ocaml.Js.Unsafe.eval_string(code));
  js(
    {|globalThis.originalOpen = indexedDB.open;
       indexedDB.open = () => (globalThis.request = {})|},
  );
  Exn.protect(
    ~finally=
      () => {
        js(
          {|indexedDB.open = originalOpen; delete globalThis.originalOpen; delete globalThis.request|},
        );
        fresh();
      },
    ~f=
      () => {
        HazelDB.kv_load_all(_ => incr(calls));
        js("request.onerror({target:request})");
        check(
          bool,
          "warning",
          true,
          Poly.equal(HazelDB.status(), LoadFailed),
        );
        check(int, "mounted once", 1, calls^);
        check(
          option(string),
          "recovered",
          Some("edit"),
          HazelDB.kv_get(key),
        );
        HazelDB.kv_save(key, "newer");
        check(
          option(string),
          "limited save",
          Some(HazelDB.journal_entry(~base=None, "newer")),
          get_item(HazelDB.journal_prefix ++ key),
        );
        HazelDB.kv_save("other", "default");
        HazelDB.kv_journal(() => HazelDB.kv_save("other", "default"));
        check(
          option(string),
          "unknown base kept",
          Some(unreconciled),
          get_item(HazelDB.journal_prefix ++ "other"),
        );
      },
  );
};

/* Deliver the requests created by each callback before committing. Like
   IndexedDB, add rejects a key already present in this store. */
let test_store = () =>
  Js_of_ocaml.Js.Unsafe.eval_string(
    {|({
      rows: new Map(),
      objectStore() {
        const tx = this, rows = tx.rows;
        const request = result => tx.request = {result};
        return {
          transaction: tx, put: () => request(), clear() { rows.clear(); return request(); },
          count: () => request(rows.size),
          getAll: () => request([...rows.keys()].sort().map(k => rows.get(k))),
          add(value,key) {
            const r = request(key);
            if (rows.has(key)) r.duplicate = true;
            else rows.set(key,value);
            return r;
          }
        };
      },
      finish() {
        while (this.request) {
          const r = this.request;
          this.request = null;
          if (r.duplicate) { r.onerror(); this.onabort(); return; }
          r.onsuccess?.();
        }
        this.oncomplete?.();
        this.oncomplete = null;
      }
    })|},
  );

let with_transaction = run => {
  open Js_of_ocaml;
  let db = Js.Unsafe.eval_string("({result: {}})");
  let tx = test_store();
  let count = LogCount.get();
  Js.Unsafe.set(
    Js.Unsafe.get(db, "result"),
    "transaction",
    Js.wrap_callback(_ => tx),
  );
  let fire = (obj, event): unit =>
    Js.Unsafe.meth_call(obj, event, [|Js.Unsafe.inject(Js.null)|]);
  fresh();
  Exn.protect(
    ~finally=
      () => {
        fresh();
        LogCount.set(count);
      },
    ~f=
      () =>
        FakePage.with_props(
          Js.Unsafe.eval_string("indexedDB"),
          [("open", Js.Unsafe.inject(Js.wrap_callback(_ => db)))],
          () => {
          run(
            () => fire(db, "onsuccess"),
            event => fire(Js.Unsafe.get(tx, "request"), event),
            event => fire(tx, event),
          )
        }),
  );
};

let rejected_put = (hidden, ()) =>
  with_transaction((opened, request, settle) => {
    HazelDB.kv_save("k", "work");
    opened();
    if (hidden) {
      HazelDB.kv_journal(() => HazelDB.kv_save("k", "latest"));
    };
    request("onerror");
    settle("oncomplete");
    check(bool, "warning", true, Poly.equal(HazelDB.status(), WriteFailed));
    check(
      option(string),
      "not committed",
      None,
      Util.Maps.StringMap.find(HazelDB.committed^, "k"),
    );
    check(
      option(string),
      "journal kept",
      Some(HazelDB.journal_entry(~base=None, hidden ? "latest" : "work")),
      get_item(HazelDB.journal_prefix ++ "k"),
    );
  });

let panel_clear = (~import_replay=false, abort, ()) =>
  with_transaction((opened, request, settle) => {
    let actions = ref([]);
    let update =
      Logged.Update.update(
        ~import_log=ignore, ~get_log_and=ignore, ~schedule_action=action =>
        actions := [action, ...actions^]
      );
    let initial = Test_LivePage.wrap(OneLessonPage.first()).model;
    let entries: Log.Entry.s = [(4., Globals(Undo)), (4., Globals(Redo))];
    let model = {
      ...initial,
      past_log: [(3., Start)],
      future_log: entries,
    };
    LogCount.set(2);
    let pending = update(Globals(Log(ClearLog)), model).model;
    opened();
    request("onsuccess");
    check(list(string), "no premature message", [], pending.replay_messages);
    check(int, "still replayable", 2, List.length(pending.future_log));
    check(int, "previous steps kept", 1, List.length(pending.past_log));
    check(int, "still pending", 0, List.length(actions^));
    if (abort) {
      settle("onabort");
      check(int, "no success", 0, List.length(actions^));
      check(int, "old log count", 2, LogCount.get());
      check(
        bool,
        "warning",
        true,
        Poly.equal(HazelDB.status(), WriteFailed),
      );
    } else {
      let before_commit =
        if (import_replay) {
          let data =
            {
              ...Test_LivePage.small_export(Off),
              log: Log.Entry.sexp_of_s(entries) |> Sexplib.Sexp.to_string,
            }
            |> Export.yojson_of_all
            |> Yojson.Safe.to_string;
          update(Globals(Log(FinishImport(Some(data)))), pending).model;
        } else {
          pending;
        };
      settle("oncomplete");
      check(int, "one confirmation", 1, List.length(actions^));
      let cleared = update(List.hd_exn(actions^), before_commit).model;
      check(
        list(string),
        "confirmed",
        ["Cleared all log entries", ...before_commit.replay_messages],
        cleared.replay_messages,
      );
      check(
        int,
        "only the original replay is cleared",
        import_replay ? 2 : 0,
        List.length(cleared.future_log),
      );
      check(int, "count cleared", 0, LogCount.get());
      check(int, "previous steps cleared", 0, List.length(cleared.past_log));
    };
  });

let rejected_clear = () =>
  with_transaction((opened, request, settle) => {
    HazelDB.kv_committed("k", "old");
    HazelDB.kv_clear();
    opened();
    request("onerror");
    settle("oncomplete");
    check(int, "settled", 0, HazelDB.pending_clears^);
    check(
      option(string),
      "base",
      Some("old"),
      Util.Maps.StringMap.find(HazelDB.committed^, "k"),
    );
    check(bool, "warning", true, Poly.equal(HazelDB.status(), WriteFailed));
  });

/* Export must finish even when opening or reading the log fails. */
let unreadable_log = (fail_open, ()) =>
  with_transaction((opened, request, _) => {
    let exports = ref([]);
    let read = () =>
      Log.get_and(log => {
        let warned = Poly.equal(HazelDB.status(), WriteFailed);
        exports := [(log, warned), ...exports^];
      });
    if (fail_open) {
      Js_of_ocaml.(
        FakePage.with_props(
          Js.Unsafe.eval_string("indexedDB"),
          [
            (
              "open",
              Js.Unsafe.eval_string("() => { throw new Error('blocked'); }"),
            ),
          ],
          read,
        )
      );
    } else {
      read();
      opened();
      request("onerror");
    };
    check(
      list(pair(string, bool)),
      "one empty log after the warning",
      [("()", true)],
      exports^,
    );
  });

/* Appending preserves both actions, in order, even with the same time. */
let equal_times = () =>
  with_transaction((opened, _, settle) => {
    let finish = () => {
      opened();
      settle("finish");
    };
    let entries: Log.Entry.s = [(4., Globals(Undo)), (4., Globals(Redo))];
    LogCount.clear();
    List.iter(
      entries,
      ~f=e => {
        Log.Entry.save(e);
        finish();
      },
    );
    let log = ref("");
    Log.get_and(text => log := text);
    finish();
    check(
      string,
      "both actions",
      Log.Entry.sexp_of_s(entries) |> Sexplib.Sexp.to_string,
      log^ |> Sexplib.Sexp.of_string |> Sexplib.Sexp.to_string,
    );
    check(int, "committed entries", 2, LogCount.get());
    check(bool, "no warning", true, Poly.equal(HazelDB.status(), Ready));
  });

/* The next append is the import marker. Replay expands it, so every
   restored entry must already precede it when the import commits. */
let import_order = () =>
  with_transaction((opened, _, settle) => {
    let finish = () => {
      opened();
      settle("finish");
    };
    let entries: Log.Entry.s = [(4., Globals(Undo)), (4., Globals(Redo))];
    let encode = es => Log.Entry.sexp_of_s(es) |> Sexplib.Sexp.to_string;
    let data = encode(entries);
    Log.import(data);
    finish();
    check(int, "all entries committed together", 2, LogCount.get());
    let marker: Log.Entry.t = (5., Globals(FinishImportAll(Some(data))));
    Log.Entry.save(marker);
    finish();
    let log = ref("");
    Log.get_and(text => log := text);
    finish();
    let decode = s => Sexplib.Sexp.of_string(s) |> Log.Entry.s_of_sexp;
    let stored = decode(log^);
    /* Flattening replaces the prefix with the marker's embedded log. */
    check(
      string,
      "stored actions followed by the import marker",
      encode(entries @ [marker]),
      encode(stored),
    );
    let replay = Log.flatten_imports(~of_data=decode, stored);
    check(string, "replayed once", data, encode(replay));
  });

let count_notifications = () =>
  with_transaction((opened, _, settle) => {
    LogCount.clear();
    let seen = ref([]);
    LogCount.on_change(() => seen := [LogCount.get(), ...seen^]);
    Exn.protect(
      ~finally=() => LogCount.on_change(() => ()),
      ~f=
        () => {
          Log.Entry.save((4., Globals(Undo)));
          opened();
          check(list(int), "no pending count", [], seen^);
          settle("finish");
          Log.DB.clear_and(() => ());
          opened();
          check(list(int), "append committed", [1], seen^);
          settle("finish");
          check(list(int), "clear committed", [0, 1], seen^);
        },
    );
  });

let failed_append = (after_count, ()) =>
  with_transaction((opened, request, settle) => {
    LogCount.set(1);
    Log.Entry.save((4., Globals(Undo)));
    opened();
    if (after_count) {
      request("onsuccess");
    };
    request("onerror");
    settle("oncomplete");
    check(int, "only committed actions count", 1, LogCount.get());
    check(bool, "warning", true, Poly.equal(HazelDB.status(), WriteFailed));
  });

let tests = [
  (
    "HazelDB.open",
    [
      test_case("aborted log clear", `Quick, panel_clear(true)),
      test_case("committed log clear", `Quick, panel_clear(false)),
      /* Import & Reset rebuilds all lessons and exercises. */
      test_case(
        "a pending clear leaves a later replay intact",
        `Slow,
        panel_clear(~import_replay=true, false),
      ),
      test_case("rejected clear", `Quick, rejected_clear),
      test_case("rejected put", `Quick, rejected_put(false)),
      test_case("rejected after hiding", `Quick, rejected_put(true)),
      test_case(
        "notify on committed count changes",
        `Quick,
        count_notifications,
      ),
      test_case("import before its marker", `Quick, import_order),
      test_case("two actions in one millisecond", `Quick, equal_times),
      test_case("log open fails", `Quick, unreadable_log(true)),
      test_case("log read fails", `Quick, unreadable_log(false)),
      test_case("log count fails", `Quick, failed_append(false)),
      test_case("log insert fails", `Quick, failed_append(true)),
      test_case("opening fails", `Quick, open_failed),
    ],
  ),
  ("HazelDB.db_name_for_branch", name_tests),
  ("HazelDB.journal", journal_tests),
];
