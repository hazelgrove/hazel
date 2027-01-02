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
        globalThis.__limit = Infinity;
        Object.defineProperty(globalThis, "localStorage", { configurable: true, writable: true, value: {
          get length() { return Object.keys(items).length; },
          key: function (i) { var k = Object.keys(items)[i]; return k === undefined ? null : k; },
          getItem: function (k) { return k in items ? items[k] : null; },
          setItem: function (k, v) { if (globalThis.__fail_set || v.length > globalThis.__limit) throw new Error("quota"); items[k] = v; },
          removeItem: function (k) { delete items[k]; },
          clear: function () { items = {}; },
        } });
      })()
      |},
    ),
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

/* The browser is asynchronous. Give each transaction a private copy and
   let tests decide when it commits, aborts, or disappears with the page.
   Record the actual put and delete requests, even redundant ones. */
module DB = {
  let js = s => ignore(Js_of_ocaml.Js.Unsafe.eval_string(s));
  let count = (s): int => Js_of_ocaml.Js.Unsafe.eval_string(s);
  let install = () =>
    js(
      {|
    globalThis.disk = new Map();
    globalThis.writes = [];
    globalThis.transactions = [];
    globalThis.hold = -1;
    globalThis.opens = [[], [], []];
    globalThis.oldOpen = indexedDB.open;
    globalThis.oldAlert = globalThis.alert;
    globalThis.alerts = [];
    globalThis.alert = message => alerts.push(message);
    (function() {
      const request = result => ({result, set onsuccess(f) { if (f) f({}) }});
      indexedDB.open = () => ({
        set onsuccess(f) {
          if (hold < 0) f({});
          else opens[hold].push(ok => ok === false ? this.onerror({}) : f({}));
        },
        result: { transaction() {
          const values = new Map(disk);
          const tx = {
            values, abort() { if(tx.onabort) tx.onabort({}) },
            objectStore() { return {
              transaction: tx,
              getAllKeys() { return request([...values.keys()]) },
              getAll() { return request([...values.values()]) },
              get(k) { return request(values.get(k)) },
              put(v,k) { writes.push([k,v]); values.set(k,v); return request(k) },
              delete(k) { writes.push([k,'']); values.delete(k); return request() },
              clear() { values.clear(); return request() }
            }}
          };
          transactions.push(tx);
          return tx;
        }}
      });
    })()
  |},
    );
  /* Delay open, before IndexedDB serializes the write transactions. */
  let hold = i => js("globalThis.hold=" ++ Int.to_string(i));
  let start = i => js("opens[" ++ Int.to_string(i) ++ "].shift()()");
  let commit = () =>
    js(
      {|
    (function(t) { globalThis.disk=t.values; if(t.oncomplete) t.oncomplete({}) })(transactions.shift())
  |},
    );
  let abort = () => js("transactions.shift().abort()");
  let pending = () => count("transactions.length");
  let entries = () => count("localStorage.length");
  let foreign_set = (k, v) =>
    ignore(
      Js_of_ocaml.Js.Unsafe.fun_call(
        Js_of_ocaml.Js.Unsafe.pure_js_expr(
          "(function(k,v){ globalThis.disk.set(k, '\\0foreign:1\\0' + v); })",
        ),
        [|
          Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(k)),
          Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(v)),
        |],
      ),
    );
  let reset_count = () => js("writes.length=0");
  let load = () => SlideStore.load_store(_ => ());
  let drain = () =>
    while (pending() > 0) {
      commit();
    };
  let crash = () => {
    /* Forget the volatile state, keeping the disk and the journal. */
    js("transactions.length=0");
    HazelDB.tab := HazelDB.new_tab();
    load();
  };
  /* Observe a snapshot of disk (and optionally replayed localStorage)
     without disturbing pending opens, transactions, writes or alerts. */
  let snapshot_run = (~replay=true, f) => {
    let saved_tab = HazelDB.tab^;
    js(
      {|
      globalThis.__snap = {
        disk: new Map(disk),
        ls: Object.fromEntries(Array.from({length: localStorage.length}, (_, i) => { const k = localStorage.key(i); return [k, localStorage.getItem(k)]; })),
        txs: transactions.slice(),
        opens: opens.map(a => a.slice()),
        writes: writes.slice(),
        alerts: alerts.slice(),
        hold: hold
      };
      globalThis.disk = new Map(__snap.disk);
      globalThis.transactions = [];
      globalThis.opens = [[], [], []];
      globalThis.hold = -1;
      |}
      ++ (replay ? "" : "localStorage.clear();"),
    );
    Fun.protect(
      ~finally=
        () => {
          HazelDB.tab := saved_tab;
          js(
            {|
          globalThis.disk = __snap.disk;
          localStorage.clear();
          for (const [k, v] of Object.entries(__snap.ls)) localStorage.setItem(k, v);
          globalThis.transactions = __snap.txs;
          globalThis.opens = __snap.opens;
          globalThis.writes = __snap.writes;
          globalThis.alerts = __snap.alerts;
          globalThis.hold = __snap.hold;
          delete globalThis.__snap;
          |},
          );
        },
      () => {
        HazelDB.tab := HazelDB.new_tab();
        load();
        drain();
        f();
      },
    );
  };
  let run = test => {
    let before = HazelDB.tab^;
    HazelDB.tab := HazelDB.new_tab();
    fake_storage();
    install();
    Fun.protect(
      ~finally=
        () => {
          HazelDB.tab := before;
          js(
            {|
          indexedDB.open=oldOpen;
          globalThis.alert=oldAlert;
          for(const k of ['oldOpen','oldAlert','alerts','transactions','writes','disk','hold','opens']) delete globalThis[k];
        |},
          );
          fake_storage();
        },
      test,
    );
  };
};

let batch_tests = {
  open HazelDB;
  let save = (name, old) =>
    kv_batch(() => {
      kv_save(name, "body " ++ name);
      kv_batch(() => kv_save("head", name));
      kv_remove(old);
    });
  let expect = (name, gone) => {
    check(option(string), "list", Some(name), kv_get("head"));
    check(option(string), "body", Some("body " ++ name), kv_get(name));
    List.iter(gone, ~f=k => check(option(string), k, None, kv_get(k)));
  };
  let case = (name, f) =>
    test_case(name, `Quick, () =>
      DB.run(() => {
        save("one", "unused");
        DB.commit();
        DB.reset_count();
        f();
      })
    );
  [
    case("one transaction, even with removals and nesting", () => {
      try(
        kv_batch(() => {
          save("two", "one");
          expect("two", ["one"]);
          raise(Exit);
        })
      ) {
      | Exit => ()
      };
      expect("one", ["two"]);
      check(int, "nothing queued", 0, DB.pending());
      save("two", "one");
      check(int, "one batch", 1, DB.pending());
      check(int, "two puts and a delete", 3, DB.count("writes.length"));
      DB.abort();
      expect("two", ["one"]);
      check(
        int,
        "no partial write",
        1,
        DB.count("+disk.has('one') - +disk.has('two')"),
      );
      kv_batch(() => ()); /* the next save needs no changes */
      DB.commit();
      DB.load();
      expect("two", ["one"]);
    }),
    case("a later save reusing a write that aborts", () => {
      save("two", "one");
      kv_batch(() => kv_save("head", "uses two"));
      DB.abort();
      DB.commit();
      DB.load();
      check(option(string), "list", Some("uses two"), kv_get("head"));
      check(
        option(string),
        "earlier put",
        Some("body two"),
        kv_get("two"),
      );
      check(option(string), "earlier removal", None, kv_get("one"));
    }),
    case("a permanently refused write cannot hold up another save", () => {
      kv_batch(() => kv_save("oversize", "too much"));
      save("two", "one");
      let refuse = () =>
        if (DB.count("+transactions[0].values.has('oversize')") == 1) {
          DB.js("transactions[0].error={name:'QuotaExceededError'}");
          DB.abort();
        } else {
          DB.commit();
        };
      refuse();
      refuse();
      kv_save("setting", "safe");
      while (DB.pending() > 0) {
        refuse();
      };
      check(int, "one warning", 1, DB.count("alerts.length"));
      DB.crash();
      expect("two", ["one", "oversize"]);
      check(option(string), "other save", Some("safe"), kv_get("setting"));
    }),
    case("a database that does not open warns and keeps the save", () => {
      DB.js(
        {|globalThis.opening=indexedDB.open;
          indexedDB.open=()=>({ set onerror(f) { f({}) } })|},
      );
      save("two", "one");
      DB.js("indexedDB.open=opening; delete globalThis.opening");
      check(int, "one warning", 1, DB.count("alerts.length"));
      kv_batch(() => ());
      DB.commit();
      DB.load();
      expect("two", ["one"]);
    }),
    case("a newer setting rejects only its own patch", () => {
      kv_journal(() => {
        kv_batch(() => kv_save("setting", "stale"));
        save("two", "one");
      });
      DB.foreign_set("setting", "other tab");
      DB.crash();
      DB.commit();
      expect("two", ["one"]);
      check(
        option(string),
        "setting",
        Some("other tab"),
        kv_get("setting"),
      );
    }),
    case("a large patch can fit without losing its backup", () => {
      DB.js("globalThis.__limit=900");
      let even = String.make(1200, 'x');
      let odd = even ++ "!";
      kv_journal(() => {
        kv_save("oversize", String.make(2200, 'x'));
        kv_save("onea", even);
        kv_save("oneb", odd);
        kv_save("some", "small 🪴");
      });
      /* Chrome suppresses dialogs during pagehide. */
      DB.js("alerts.length=0");
      DB.crash();
      DB.drain();
      check(int, "warn on the next open", 1, DB.count("alerts.length"));
      check(int, "consumed", 0, DB.entries());
      check(option(string), "even length", Some(even), kv_get("onea"));
      check(option(string), "odd length", Some(odd), kv_get("oneb"));
      check(
        option(string),
        "independent save",
        Some("small 🪴"),
        kv_get("some"),
      );
      expect("one", ["oversize"]);
    }),
    case("a refused replay leaves independent changes intact", () => {
      kv_journal(() => {
        kv_save("over", "large");
        save("two", "one");
      });
      check(int, "two entries", 2, DB.entries());
      DB.crash();
      DB.abort();
      DB.commit();
      expect("two", ["one", "over"]);
      check(int, "kept only the failed entry", 1, DB.entries());
      DB.crash();
      DB.commit();
      check(option(string), "retried", Some("large"), kv_get("over"));
    }),
    case("a second tab collected a reused item", () => {
      DB.js("disk.delete('one')");
      DB.foreign_set("head", "other");
      kv_tx(
        ~id="head",
        ~read=["head"],
        ~ops=[("head", Some("edited"))],
        ~apply=
          c => {
            let st = (c.writer, c.seq);
            let f_st = Option.map(c.found("head"), ~f=fst);
            Option.equal(
              stamp_equal,
              f_st,
              Option.map(c.base("head"), ~f=fst),
            )
              ? [("head", st, Some("edited"))]
              : [("head", st, c.view("head")), ("one", st, c.view("one"))];
          },
        ~journal=_ => [],
        (),
      );
      DB.commit();
      DB.load();
      check(option(string), "restored", Some("body one"), kv_get("one"));
    }),
    case("a later edit drops a piece before the first write starts", () => {
      DB.js("disk.delete('one')");
      DB.foreign_set("head", "other");
      DB.hold(0);
      kv_tx(
        ~id="head",
        ~read=["head"],
        ~ops=[("head", Some("edited"))],
        ~apply=
          c => {
            let st = (c.writer, c.seq);
            [("head", st, c.view("head")), ("one", st, c.view("one"))];
          },
        ~journal=_ => [],
        (),
      );
      save("two", "one");
      DB.start(0);
      DB.commit();
      check(
        int,
        "the first program is whole",
        1,
        DB.count("+disk.has('one')"),
      );
      DB.start(0);
      DB.commit();
      DB.hold(-1);
      DB.load();
      expect("two", ["one"]);
    }),
    case("journal replay is one transaction and survives an abort", () => {
      kv_journal(() => save("two", "one"));
      expect("one", ["two"]);
      check(int, "one entry", 1, DB.entries());
      DB.crash();
      check(int, "same transaction as the read", 1, DB.pending());
      DB.abort();
      expect("one", ["two"]);
      check(int, "kept", 1, DB.entries());
      DB.crash();
      DB.commit();
      check(int, "consumed", 0, DB.entries());
      DB.load();
      expect("two", ["one"]);
    }),
    case("failed replay cannot overwrite another tab on the next flush", () => {
      kv_journal(() => save("two", "one"));
      DB.crash();
      DB.abort();
      DB.foreign_set("head", "other");
      kv_batch(() => kv_save("unrelated", "later"));
      DB.commit();
      DB.load();
      check(option(string), "newer list", Some("other"), kv_get("head"));
      check(option(string), "old body", Some("body one"), kv_get("one"));
      check(option(string), "no orphan", None, kv_get("two"));
    }),
    case("a newer list rejects the whole journal", () => {
      kv_journal(() => save("two", "one"));
      DB.foreign_set("head", "other");
      DB.crash();
      check(option(string), "other tab", Some("other"), kv_get("head"));
      check(
        option(string),
        "no deletion",
        Some("body one"),
        kv_get("one"),
      );
      check(option(string), "no orphan", None, kv_get("two"));
      check(int, "discarded", 0, DB.entries());
    }),
    case("lost, committed and queued writes at close", () => {
      List.iter(
        [0, 1, 2],
        ~f=n => {
          save("two", "one");
          kv_batch(() => kv_save("left", "also pending"));
          kv_journal(() => save("three", "two"));
          for (_i in 1 to n) {
            DB.commit();
          };
          DB.crash();
          DB.drain();
          expect("three", ["two", "one"]);
          check(
            option(string),
            "off screen",
            Some("also pending"),
            kv_get("left"),
          );
          kv_batch(() => {
            save("one", "three");
            kv_remove("left");
          });
          DB.commit();
        },
      )
    }),
    case("a partial match of separate pending bases is stale", () => {
      save("two", "one");
      kv_journal(() => save("three", "two"));
      DB.foreign_set("head", "two"); /* no body 'two' */
      DB.crash();
      check(option(string), "no new body", None, kv_get("three"));
      check(option(string), "kept", Some("body one"), kv_get("one"));
    }),
    case("a late write while hidden cannot discard the journal", () => {
      kv_journal(() => save("two", "one"));
      DB.js("document.visibilityState='hidden'");
      Fun.protect(
        ~finally=() => DB.js("delete document.visibilityState"),
        () => {
          kv_save("setting", "late");
          DB.commit();
        },
      );
      DB.crash();
      DB.drain();
      expect("two", ["one"]);
      check(
        option(string),
        "independent write",
        Some("late"),
        kv_get("setting"),
      );
    }),
    case("hide, undo, hide again or exceed quota", () => {
      /* Undo after a dirty hide writes a revert entry until a live commit
         clears the dirty mark, protecting against an in-flight replay. */
      kv_journal(() => save("two", "one"));
      kv_journal(() => save("one", "two"));
      check(int, "revert journaled", 1, DB.entries());
      DB.crash();
      DB.drain();
      expect("one", ["two"]);
      /* After a live commit, a clean hide writes nothing. */
      kv_journal(() => ());
      check(int, "clean hide writes nothing", 0, DB.entries());
      kv_journal(() => save("two", "one"));
      set_fail(true);
      kv_journal(() => save("three", "one"));
      DB.crash();
      expect("one", ["two", "three"]);
    }),
    case("another tab recovers the journal of a page that stays open", () => {
      /* The journal of an edit, its recovery, and the page's next hide. */
      let case = (~between=() => (), next) => {
        kv_journal(() => save("two", "one"));
        let page = tab^;
        DB.crash();
        DB.drain();
        expect("two", ["one"]);
        between();
        DB.drain();
        tab := page;
        kv_journal(next);
        DB.crash();
        DB.drain();
      };
      case(() => save("three", "one"));
      expect("three", ["one", "two"]);
      kv_batch(() => save("one", "three"));
      DB.drain();
      /* The page took its edit back. */
      case(() => ());
      expect("one", ["two"]);
      case(~between=() => save("other", "two"), () => save("three", "one"));
      expect("other", ["one", "two", "three"]);
    }),
    case("single writes follow the same journal rules", () => {
      DB.js("localStorage.setItem('hazel-unsaved:other user','unrelated')");
      kv_save("setting", "pending");
      kv_journal(() => kv_save("setting", "new"));
      DB.commit();
      DB.crash();
      DB.commit();
      check(
        option(string),
        "followed pending write",
        Some("new"),
        kv_get("setting"),
      );
      kv_journal(() => kv_save("setting", "new"));
      check(int, "just the other build", 1, DB.entries());
      kv_journal(() => kv_save("setting", "undo"));
      kv_journal(() => kv_save("setting", "new"));
      /* Visible undo drops the hide journal and commits the revert. */
      kv_save("setting", "new");
      DB.drain();
      check(int, "visible undo dropped journal", 1, DB.entries());
      kv_journal(() => kv_save("setting", "new"));
      check(int, "clean hide after commit", 1, DB.entries());
      /* Pre-existing unstamped records are kept with the sentinel stamp ("", 0),
         and newly saved payloads containing or starting with NUL round-trip. */
      DB.js("disk.set('legacy', 'unstamped')");
      DB.js("disk.set('with_nul', 'a:1\\0b')");
      DB.crash();
      check(
        option(string),
        "unstamped kept",
        Some("unstamped"),
        kv_get("legacy"),
      );
      check(
        option(string),
        "unstamped with NUL kept",
        Some("a:1\000b"),
        kv_get("with_nul"),
      );
      kv_save("leading_nul", "\000fake:1\000payload");
      DB.drain();
      DB.crash();
      check(
        option(string),
        "leading NUL payload round-trips",
        Some("\000fake:1\000payload"),
        kv_get("leading_nul"),
      );
      blocked_storage();
      kv_journal(() => kv_save("setting", "blocked"));
      DB.crash();
      check(
        option(string),
        "no local storage",
        Some("new"),
        kv_get("setting"),
      );
    }),
    case("an exception opening the database warns and keeps the save", () => {
      DB.js(
        {|globalThis.opening=indexedDB.open;
        indexedDB.open=()=>{throw new DOMException("blocked","SecurityError")}|},
      );
      Fun.protect(
        ~finally=
          () => DB.js("indexedDB.open=opening; delete globalThis.opening"),
        () => save("two", "one"),
      );
      check(int, "one warning", 1, DB.count("alerts.length"));
      kv_batch(() => ());
      DB.commit();
      DB.load();
      expect("two", ["one"]);
    }),
    case("a refused reset warns about the reset and keeps the page", () => {
      let reloaded = ref(false);
      let reset = () => clear_all(~callback=() => reloaded := true, ());
      reset();
      DB.js("transactions[0].error = new Error('blocked')");
      DB.abort();
      DB.abort();
      check(int, "one reset warning", 1, DB.count("alerts.length"));
      check(int, "reset failed", 1, DB.count("+/reset/i.test(alerts[0])"));
      DB.hold(0);
      reset();
      DB.js("opens[0].splice(0).forEach(f=>f(false))");
      DB.hold(-1);
      check(
        int,
        "refused open",
        2,
        DB.count("alerts.filter(s=>/reset/i.test(s)).length"),
      );
      check(bool, "page stays open", false, reloaded^);
      expect("one", []);
      kv_save("setting", "new");
      DB.commit();
      check(
        int,
        "can still save",
        1,
        DB.count(
          "+(disk.get('setting').slice(disk.get('setting').indexOf('\\0',1)+1)==='new')",
        ),
      );
    }),
    case("a reset before reload suspends all saves", () => {
      kv_journal(() => save("two", "one"));
      let reloaded = ref(false);
      clear_all(~callback=() => reloaded := true, ());
      check(bool, "do not reload on request success", false, reloaded^);
      save("three", "one");
      kv_journal(() => kv_save("setting", "stale"));
      check(option(string), "none in cache", None, kv_get("head"));
      check(int, "none journaled", 0, DB.entries());
      DB.commit();
      check(bool, "wait for the log too", false, reloaded^);
      DB.commit();
      check(bool, "reload after commit", true, reloaded^);
      check(int, "still empty on disk", 0, DB.count("disk.size"));
    }),
    case("clear discards old batches and a new save follows the clear", () => {
      save("two", "one");
      kv_journal(() => save("three", "two"));
      kv_clear();
      check(int, "discarded", 0, DB.entries());
      kv_journal(() => save("four", "two"));
      DB.commit();
      DB.commit();
      DB.crash();
      DB.commit();
      DB.load();
      expect("four", ["one", "two", "three"]);
    }),
  ];
};

let tests = [
  ("HazelDB.batch", batch_tests),
  ("HazelDB.db_name_for_branch", name_tests),
];
