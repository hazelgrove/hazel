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
let reset_memory = () => {
  HazelDB.cache := Util.Maps.StringMap.empty;
  HazelDB.committed := Util.Maps.StringMap.empty;
  HazelDB.pending := Util.Maps.StringMap.empty;
  HazelDB.pending_clears := 0;
  HazelDB.journaled := Util.Maps.StringMap.empty;
  HazelDB.journaling := false;
  HazelDB.saves_suspended := false;
};

let fresh = () => {
  fake_storage();
  reset_memory();
};

/* Drain opens in order, with all requests from one transaction working
   on a private snapshot until commit. A request failure rolls it back. */
let transactions = () =>
  Js_of_ocaml.Js.Unsafe.eval_string(
    {|
    (() => {
      const opens = [], tables = {kv: new Map(), log: new Map()};
      let fail = 0;
      function transaction(names) {
        const copies = {}, requests = [];
        let aborted = false;
        const tx = {
          abort() { aborted = true; },
          objectStore(name) {
            if (!names.includes(name)) throw Error("outside transaction");
            const rows = copies[name] ??= new Map(tables[name]);
            const keys = () => [...rows.keys()].sort();
            function request(run) {
              const r = {};
              requests.push(() => { r.result = run(); if (!aborted) r.onsuccess?.(); });
              return r;
            }
            function write(key, value, add) {
              return request(() => {
                if (--fail === 0 || (add && rows.has(key))) {
                  aborted = true;
                  return;
                }
                rows.set(key, value);
                return key;
              });
            }
            return {
              transaction: tx,
              get: k => request(() => rows.get(k)),
              count: () => request(() => rows.size),
              getAll: range =>
                request(() =>
                  keys()
                    .filter(k =>
                      (!range || range.lower === undefined || (range.openLower ? k > range.lower : k >= range.lower)) &&
                      (!range || range.upper === undefined || (range.openUpper ? k < range.upper : k <= range.upper))
                    )
                    .map(k => rows.get(k))
                ),
              getAllKeys: () => request(keys),
              openCursor() {
                const r = {}, iterator = keys().values();
                const next = () => {
                  const k = iterator.next();
                  r.result = k.done ? null : {
                    key: k.value, value: rows.get(k.value),
                    continue() { requests.push(next); }
                  };
                  r.onsuccess();
                };
                requests.push(next);
                return r;
              },
              clear: () => request(() => rows.clear()),
              delete: k => request(() => {
                if (--fail === 0) aborted = true;
                else rows.delete(k);
              }),
              put: (v,k) => write(k,v,false),
              add: (v,k) => write(k,v,true)
            };
          },
          finish() {
            for (const run of requests) if (!aborted) run();
            if (aborted) return tx.onabort?.();
            Object.assign(tables, copies);
            tx.oncomplete?.();
          }
        };
        return tx;
      }
      return {
        open() {
          const pending = [];
          const r = {result: {close() {}, transaction(names) {
            const tx = transaction(names);
            pending.push(tx);
            return tx;
          }}};
          opens.push(failOpen => {
            if (failOpen) return r.onerror();
            r.onsuccess();
            pending.forEach(tx => tx.finish());
          });
          return r;
        },
        get(k) { return tables.kv.get(k); },
        seedLog(k, v) { tables.log.set(k, v); },
        flush(n, failOpen) { fail = n; while (opens.length) opens.shift()(failOpen); }
      };
    })()
    |},
  );

type flush = (~fail_at: int=?, ~fail_open: bool=?, unit) => unit;

let reload = (flush: flush) => {
  reset_memory();
  let loaded = ref(false);
  HazelDB.kv_load_all(_ => loaded := true);
  flush();
  check(bool, "read database on reload", true, loaded^);
};

let in_database = f => {
  open Js_of_ocaml;
  let db = transactions();
  let flush = (~fail_at=0, ~fail_open=false, ()): unit =>
    Js.Unsafe.meth_call(
      db,
      "flush",
      [|Js.Unsafe.inject(fail_at), Js.Unsafe.inject(Js.bool(fail_open))|],
    );
  let get = key =>
    Js.Optdef.to_option(
      Js.Unsafe.meth_call(db, "get", [|Js.Unsafe.inject(Js.string(key))|]),
    )
    |> Option.map(~f=Js.to_string);
  FakePage.with_props(FakePage.window, [("indexedDB", db)], () =>
    f(~flush, ~get)
  );
};

let with_transactions = f => {
  let count = LogCount.get();
  fresh();
  Exn.protect(
    ~finally=
      () => {
        fresh();
        LogCount.set(count);
      },
    ~f=() => in_database(f),
  );
};

/* For round trips starting with a populated cache, finish the import
   before reading it back. The usual Node stub never answers an open. */
let commit = f =>
  in_database((~flush, ~get as _) => {
    let x = f();
    flush();
    x;
  });

let update = (apply, action: Page.Update.t, model) => {
  let send = (~schedule_action=_ => (), action, model) => {
    let result: Updated.t(_) =
      apply(
        ~import_log=_ => (),
        ~get_log_and=_ => (),
        ~schedule_action,
        action,
        model,
      );
    result.model;
  };
  switch (action) {
  | Globals(FinishImportAll(Some(_))) =>
    let queued = ref([]);
    let model =
      commit(() =>
        send(~schedule_action=a => queued := [a, ...queued^], action, model)
      );
    List.fold(List.rev(queued^), ~init=model, ~f=(m, a) => send(a, m));
  /* Only file imports need a transaction in these page tests. */
  | other => send(other, model)
  };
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
      HazelDB.kv_journal(() => ());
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
      HazelDB.kv_save("re-saved", "v2");
      /* as in Editors.Store.reset */
      HazelDB.kv_clear();
      HazelDB.kv_save("re-saved", "v1");
      HazelDB.kv_journal(() => ());
      /* v2 and the clear commit, the write of v1 is lost */
      HazelDB.kv_committed("re-saved", "v2");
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

let tests = [
  ("HazelDB.db_name_for_branch", name_tests),
  ("HazelDB.journal", journal_tests),
];
