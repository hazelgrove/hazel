/* Single shared IndexedDB database for all Hazel persistence.
   Two object stores:
   - "log": append-only action log (used by Log.re)
   - "kv": key-value store for all app state (settings, editors, agents, etc.)

   All modules that need persistence go through this single database
   to avoid version-coordination issues between independent databases.

   KV operations maintain an in-memory cache so that reads are synchronous.
   The cache is populated at startup via kv_load_all, then kept in sync
   by kv_save/kv_clear. Callers never interact with the cache
   directly — they just use kv_save/kv_get/kv_clear. */

open Ezjs_idb;

module IDBStore = Ezjs_idb.Store(StringTr, StringTr);

type db = Ezjs_min.t(Types.iDBDatabase);

/* One database per git branch, so builds of different branches served from
   the same origin (every preview on build.hazel.org) keep separate saved
   state: a branch that changes a persisted type can't clobber, or be
   clobbered by, another branch's data (#2204, and see #2454). `dev`, and
   builds made outside a git checkout or from a detached HEAD, keep the
   original name, so existing saved state there is untouched. The branch is
   baked in at build time by scripts/build-info.sh. */
let db_name_for_branch = (branch: string): string =>
  switch (branch) {
  | "dev"
  | "unknown"
  | "HEAD" => "hazel"
  | branch => "hazel:" ++ branch
  };

let db_name = db_name_for_branch(BuildInfo.branch);
let log_table = "log";
let kv_table = "kv";

let log_store = (db: db): IDBStore.store =>
  IDBStore.store(~mode=READWRITE, db, log_table);

let kv_store = (db: db): IDBStore.store =>
  IDBStore.store(~mode=READWRITE, db, kv_table);

let with_db = (~failed=() => (), f): unit => {
  let error = _: unit => {
    failed();
    print_endline("ERROR: HazelDB.open");
  };
  let upgrade = (db: db, e: db_upgrade): unit =>
    if (e.new_version >= 1 && e.old_version == 0) {
      ignore(IDBStore.create(db, log_table));
      ignore(IDBStore.create(db, kv_table));
    };
  openDB(~upgrade, ~error, ~version=1, db_name, db => f(db));
};

/* === KV operations === */

module KV = Util.Maps.StringMap;
module Js = Js_of_ocaml.Js;

type reconcile =
  (~writing: string => bool, option(string), option(string)) => string;
type change = {
  value: option(string),
  dependencies: option(unit => list(string)),
  guard: option(string),
  reconcile: option((option(string), reconcile)),
};
type batch = KV.t(change);

/* The page sees writes immediately in cache. Only a successful transaction
   advances committed, the base for this tab's unload journal. */
type tab = {
  mutable cache: KV.t(string),
  mutable committed: KV.t(string),
  mutable staged: option(batch),
  mutable writing: batch,
  mutable waiting: list(batch),
  mutable failed: list(batch),
  mutable journal: option(list(batch)),
  mutable entries: list(string),
  mutable suspended: bool,
  mutable warned: bool,
};

let new_tab = () => {
  cache: KV.empty,
  committed: KV.empty,
  staged: None,
  writing: KV.empty,
  waiting: [],
  failed: [],
  journal: None,
  entries: [],
  suspended: false,
  warned: false,
};

let tab = ref(new_tab());
let kv_get = key => KV.find(tab^.cache, key);
let kv_committed = key => KV.find(tab^.committed, key);
let kv_keys = () => KV.keys(tab^.cache);
let journaling = () => Option.is_some(tab^.journal);

let warn = (~reopening=false, t) =>
  if (!t.warned) {
    t.warned = true;
    Util.JsUtil.alert(
      reopening
        ? "Hazel could not save all changes before the page closed. Check your recent edits and the available storage in this browser."
        : "Hazel could not save your latest changes in this browser. Export your work before closing the page and check the available storage.",
    );
  };

let on_settle =
    (
      ~saving=?,
      st: IDBStore.store,
      ~aborted: unit => unit,
      committed: unit => unit,
    ) => {
  st##.transaction##.oncomplete :=
    Ezjs_min.AOpt.def(Js.wrap_callback(_ => committed()));
  st##.transaction##.onabort :=
    Ezjs_min.AOpt.def(
      Js.wrap_callback(_ => {
        aborted();
        if (Ezjs_min.AOpt.test(st##.transaction##.error)) {
          Option.iter(saving, ~f=t => warn(t));
        };
      }),
    );
};

let apply = (view, changes) =>
  KV.fold(changes, ~init=view, ~f=(~key, ~data, view) =>
    KV.change(view, key, ~f=_ => data.value)
  );

/* Coalesce only saves of the same keys (including a slide and its
   conversation). A failed write or a stale journal entry for a setting
   must never veto the program next to it. */
let same = Option.equal(String.equal);
let writes = c =>
  switch (c.reconcile) {
  | None => true
  | Some((before, _)) => !same(before, c.value)
  };

/* Two saves which both update a list can commit independently because
   they each reconcile it in the transaction. On unload they need one
   patch if both change it, since the patch stores just the final bytes. */
let touches = (journal, a, b) =>
  KV.existsi(a, ~f=(~key, ~data) =>
    (journal || Option.is_none(data.reconcile))
    && writes(data)
    && (
      Option.exists(KV.find(b, key), ~f=writes)
      || Option.exists(data.guard, ~f=KV.mem(b))
    )
  );
let related = (journal, a, b) =>
  touches(journal, a, b) || touches(journal, b, a);
let overlay = (~key as _, old, next) =>
  switch (old.reconcile, next.reconcile) {
  | (Some((before, _)), Some((_, f))) => {
      ...next,
      reconcile: Some((before, f)),
    }
  | _ => next
  };
let enqueue = (~journal=false, queue, changes) =>
  if (!KV.exists(changes, ~f=writes)) {
    queue;
  } else {
    let (same, other) =
      List.partition_tf(queue, ~f=related(journal, changes));
    other
    @ [
      List.fold_right(same, ~init=changes, ~f=(old, next) =>
        KV.add_all(old, next, ~combine=overlay)
      ),
    ];
  };

let resolve = (changes, before, found, merge: reconcile, value) =>
  same(before, found)
    ? value : merge(~writing=KV.mem(changes), before, found);

let queue_requests = (t, st: IDBStore.store, view, changes, written) => {
  let safely = f =>
    try(f()) {
    | _ =>
      st##.transaction##abort;
      warn(t);
    };
  let put = (key, v) => IDBStore.put(~key, st, v);
  let get = (key, f) =>
    IDBStore.get(st, found => safely(() => f(found)), IDBStore.K(key));
  /* A different tab can have collected definitions this tab still uses.
     Read the old list before replacing it, in this same transaction. */
  let check = (key, guard, keys) =>
    get(key, found =>
      if (!same(found, KV.find(t.committed, key))) {
        List.iter(keys(), ~f=k =>
          if (!KV.mem(changes, k)) {
            put(k, KV.find_exn(view, k));
          }
        );
        /* A deletion may also have removed the conversation. */
        if (Option.is_none(found)) {
          Option.iter(guard, ~f=k =>
            if (!KV.mem(changes, k)) {
              get(k, v =>
                if (Option.is_none(v)) {
                  Option.iter(KV.find(view, k), ~f=put(k));
                }
              );
            }
          );
        };
      }
    );
  safely(() =>
    KV.iteri(
      changes,
      ~f=(~key, ~data) => {
        Option.iter(data.dependencies, ~f=check(key, data.guard));
        switch (data.value, data.reconcile) {
        | (Some(v), Some((before, merge))) =>
          get(
            key,
            found => {
              let value = resolve(changes, before, found, merge, v);
              if (!same(Some(value), found)) {
                put(key, value);
              };
              written :=
                KV.set(
                  written^,
                  ~key,
                  ~data={
                    ...data,
                    value: Some(value),
                  },
                );
            },
          )
        | (Some(v), None) => put(key, v)
        | (None, _) => IDBStore.delete(st, IDBStore.K(key))
        };
      },
    )
  );
};

/* One transaction in flight. On abort, a later save of the same keys
   needs any changes it reused. Otherwise park the batch until the next
   save and let unrelated writes through now. A clear retires the queue.
   Whatever failed is older than what waits, and joins it in that order:
   where two saves share a key, such as the slide list, the later one wins. */
let rec flush = t =>
  switch (t.waiting) {
  | [changes, ...rest] when KV.is_empty(t.writing) =>
    /* A later save may remove pieces from the cache before open returns. */
    let view = t.cache;
    let written = ref(changes);
    t.writing = changes;
    t.waiting = rest;
    let current = () => phys_equal(t.writing, changes);
    let finish = ok =>
      if (current()) {
        t.writing = KV.empty;
        if (ok) {
          t.committed = apply(t.committed, written^);
        } else if (List.exists(t.waiting, ~f=related(false, changes))) {
          t.waiting =
            List.fold(
              t.waiting,
              ~init=[changes],
              ~f=enqueue(~journal=false),
            );
        } else {
          t.failed = t.failed @ [changes];
        };
        flush(t);
      };
    let aborted = () => finish(false);
    let failed = () => {
      aborted();
      warn(t);
    };
    with_db(~failed, db =>
      if (current()) {
        let st = kv_store(db);
        on_settle(~saving=t, st, ~aborted, () => finish(true));
        queue_requests(t, st, view, changes, written);
      }
    );
  | _ => ()
  };

/* Unload journal. Chrome may drop IndexedDB writes as the page closes.
   A build has its own prefix, and each tab replaces only its own entries
   when hidden again. Reading localStorage can itself throw. */
let journal_prefix = "hazel-unsaved:" ++ db_name ++ " ";
let local_storage = () =>
  try(Js.Optdef.to_option(Js_of_ocaml.Dom_html.window##.localStorage)) {
  | _ => None
  };

let drop_entries = t =>
  if (!List.is_empty(t.entries)) {
    Option.iter(local_storage(), ~f=ls =>
      List.iter(t.entries, ~f=k => ls##removeItem(Js.string(k)))
    );
    t.entries = [];
  };

let kv_batch = (f: unit => unit) => {
  let t = tab^;
  if (!t.suspended) {
    switch (t.staged) {
    | Some(_) => f()
    | None =>
      let before = t.cache;
      t.staged = Some(KV.empty);
      switch (f()) {
      | exception exn =>
        t.cache = before;
        t.staged = None;
        raise(exn);
      | () =>
        let changes = Option.value_exn(t.staged);
        t.staged = None;
        switch (t.journal) {
        | Some(queue) =>
          t.journal = Some(enqueue(~journal=true, queue, changes))
        | None =>
          drop_entries(t);
          t.waiting = enqueue(t.failed @ t.waiting, changes);
          t.failed = [];
          flush(t);
        };
      };
    };
  };
};

let change = (~dependencies=?, ~guard=?, ~reconcile=?, key, value) => {
  let t = tab^;
  let before = KV.find(t.cache, key);
  if (!same(before, value) || Option.is_some(reconcile)) {
    kv_batch(() => {
      t.cache = KV.change(t.cache, key, ~f=_ => value);
      t.staged =
        Some(
          KV.set(
            Option.value_exn(t.staged),
            ~key,
            ~data={
              value,
              dependencies,
              guard,
              reconcile: Option.map(reconcile, ~f=f => (before, f)),
            },
          ),
        );
    });
  } else if (!List.is_empty(t.failed) || !List.is_empty(t.entries)) {
    kv_batch(() => ());
  };
};

let kv_remove = key => change(key, None);
let kv_save = (~dependencies=?, ~guard=?, ~reconcile=?, key, value) =>
  change(~dependencies?, ~guard?, ~reconcile?, key, Some(value));

/* A list is a change relative to the page's previous list. Only the
   concrete writes need to match a single previous state exactly. */
[@deriving sexp]
type patch = {
  bases: list(string),
  entries: list((string, option(string))),
  lists: list((string, option(string), string)),
};
let fingerprint = (entries, view) =>
  List.map(entries, ~f=((k, _)) =>
    Option.value_map(KV.find(view, k), ~default="-", ~f=Stdlib.Digest.string)
  )
  |> String.concat(~sep=" ")
  |> Stdlib.Digest.string
  |> Stdlib.Digest.to_hex;

/* localStorage counts UTF-16 code units. On quota failure, two ASCII
   characters fit in one, never a surrogate. A space after the sexp pads
   an odd length. Only packed entries start with '!'. */
let journal_string = (~pack, s: Js.t(Js.js_string)): Js.t(Js.js_string) =>
  Js.Unsafe.fun_call(
    Js.Unsafe.pure_js_expr(
      {|(function(pack, s) {
      if (pack) {
        if (/[^\x00-\x7f]/.test(s)) return s;
        return '!' + new TextDecoder('utf-16le').decode(new TextEncoder().encode(s.length % 2 ? s + ' ' : s));
      }
      if (s[0] !== '!') return s;
      const bytes = new DataView(new ArrayBuffer(2 * (s.length - 1)));
      for (let i = 1; i < s.length; i++) bytes.setUint16(2 * (i - 1), s.charCodeAt(i), true);
      return new TextDecoder().decode(bytes);
    })|},
    ),
    [|Js.Unsafe.inject(Js.bool(pack)), Js.Unsafe.inject(s)|],
  );

let kv_journal = save => {
  let t = tab^;
  let before = t.cache;
  let pending =
    List.fold(
      t.failed @ [t.writing, ...t.waiting],
      ~init=[],
      ~f=enqueue(~journal=true),
    );
  t.journal = Some(pending);
  Fun.protect(
    () => {
      save();
      drop_entries(t);
      Option.iter(
        local_storage(),
        ~f=ls => {
          /* An in-flight transaction can still commit after the last
             callback, as can the queued changes behind it. */
          let views = [t.committed, apply(t.committed, t.writing), before];
          List.iter(
            Option.value_exn(t.journal),
            ~f=changes => {
              let (entries, lists) =
                KV.to_alist(changes)
                |> List.partition_map(~f=((key, data)) =>
                     switch (data.value, data.reconcile) {
                     | (Some(v), Some((before, _))) =>
                       Second((key, before, v))
                     | _ => First((key, data.value))
                     }
                   );
              let bases = List.map(views, ~f=fingerprint(entries));
              let text =
                Sexplib.Sexp.to_string(
                  sexp_of_patch({
                    bases,
                    entries,
                    lists,
                  }),
                );
              let key = journal_prefix ++ Util.Id.to_string(Util.Id.mk());
              try({
                let put = s => ls##setItem(Js.string(key), s);
                let s = Js.string(text);
                try(put(s)) {
                | _ =>
                  try(put(journal_string(~pack=true, s))) {
                  /* Browsers can suppress alerts during pagehide. */
                  | _ => put(Js.string(""))
                  }
                };
                t.entries = [key, ...t.entries];
              }) {
              | _ => warn(t)
              };
            },
          );
        },
      );
    },
    ~finally=
      () => {
        t.journal = None;
        t.cache = before;
      },
  );
};

let journal_items = ls =>
  List.init(ls##.length, ~f=i => Js.Opt.to_option(ls##key(i)))
  |> List.filter_map(~f=k => Option.map(k, ~f=Js.to_string))
  |> List.filter(~f=String.is_prefix(~prefix=journal_prefix));

let clear_failed = () =>
  Util.JsUtil.alert(
    "Hazel could not finish resetting the data in this browser. Please try again.",
  );

let clear_table = (~failed=clear_failed, store, callback) =>
  with_db(
    ~failed,
    db => {
      let st = store(db);
      on_settle(st, ~aborted=failed, callback);
      IDBStore.clear(st);
    },
  );

let clear_kv = (~failed=?, callback) => {
  Option.iter(local_storage(), ~f=ls =>
    List.iter(journal_items(ls), ~f=k => ls##removeItem(Js.string(k)))
  );
  let t = tab^;
  t.entries = [];
  t.writing = KV.empty;
  t.waiting = [];
  t.failed = [];
  t.cache = KV.empty;
  t.committed = KV.empty;
  clear_table(~failed?, kv_store, callback);
};
let kv_clear = (~callback=() => (), ()) => clear_kv(callback);

/* Replay each independent patch in the very transaction which checked
   its bases. A refused patch remains for the next startup. A later patch
   still gets its own transaction, and the page sees only committed data. */
let kv_load_all =
    (
      ~unreferenced=(~get as _, _) => [],
      ~replay_list=(~get as _, ~writing as _, _, _, _) =>
                     failwith("unknown list"),
      callback,
    ) => {
  let t = tab^;
  let ready = view => {
    t.cache = view;
    t.committed = view;
    callback(KV.to_alist(view));
  };
  let journal =
    Option.value_map(local_storage(), ~default=[], ~f=ls =>
      List.map(journal_items(ls), ~f=k => (ls, Js.string(k)))
    );
  with_db(db => {
    let rec load = journal => {
      let st = kv_store(db);
      let error = _ => print_endline("ERROR: HazelDB.kv_load_all");
      /* Both bulk requests see the same key order and snapshot. */
      IDBStore.get_all_keys(~error, st, keys =>
        IDBStore.get_all(
          ~error,
          st,
          values => {
            let view = KV.of_list(List.zip_exn(keys, values));
            let sweep = (view, keys) =>
              List.fold(
                unreferenced(~get=KV.find(view), keys),
                ~init=view,
                ~f=(view, key) => {
                  IDBStore.delete(st, IDBStore.K(key));
                  KV.remove(view, key);
                },
              );
            let rec next =
              fun
              | [] => ready(sweep(view, keys))
              | [(ls, key), ...rest] =>
                switch (Js.Opt.to_option(ls##getItem(key))) {
                | None => next(rest)
                | Some(text) when text##.length == 0 =>
                  ls##removeItem(key);
                  warn(~reopening=true, t);
                  next(rest);
                | Some(text) =>
                  let restore = () => {
                    let { bases, entries, lists } =
                      patch_of_sexp(
                        Sexplib.Sexp.of_string(
                          Js.to_string(journal_string(~pack=false, text)),
                        ),
                      );
                    if (!
                          List.mem(
                            bases,
                            fingerprint(entries, view),
                            ~equal=String.equal,
                          )) {
                      None;
                    } else {
                      let writes = KV.of_list(entries);
                      let get = KV.find(view);
                      let changes =
                        List.fold(
                          lists,
                          ~init=writes,
                          ~f=(out, (key, before, value)) => {
                            let merged =
                              replay_list(
                                ~get,
                                ~writing=KV.mem(writes),
                                key,
                                before,
                                value,
                              );
                            same(get(key), Some(merged))
                              ? out : KV.set(out, ~key, ~data=Some(merged));
                          },
                        );
                      Some(
                        KV.map(changes, ~f=value =>
                          {
                            value,
                            dependencies: None,
                            guard: None,
                            reconcile: None,
                          }
                        ),
                      );
                    };
                  };
                  switch (restore()) {
                  | Some(changes) =>
                    let updated = apply(view, changes);
                    let updated =
                      List.is_empty(rest)
                        ? sweep(updated, KV.keys(updated)) : updated;
                    let finish = ok => {
                      if (ok) {
                        ls##removeItem(key);
                      };
                      if (List.is_empty(rest)) {
                        ready(ok ? updated : view);
                      } else {
                        load(rest);
                      };
                    };
                    on_settle(
                      ~saving=t,
                      st,
                      ~aborted=() => finish(false),
                      () => finish(true),
                    );
                    queue_requests(t, st, view, changes, ref(changes));
                  | exception _
                  | None =>
                    ls##removeItem(key);
                    next(rest);
                  };
                };
            next(journal);
          },
        )
      );
    };
    load(journal);
  });
};

/* === Log operations === */

let log_add = (key: string, value: string): unit =>
  with_db(db => IDBStore.add(~key, ~callback=_ => (), log_store(db), value));

let log_get_all = (f: list(string) => unit): unit => {
  let error = _ => print_endline("ERROR: HazelDB.log_get_all");
  with_db(db => IDBStore.get_all(~error, log_store(db), f));
};

let log_clear = (~callback=() => (), ()): unit =>
  clear_table(log_store, callback);

/* === Database-level operations === */

/* Clear all data from all tables and legacy localStorage.
   Used by "Reset Hazel". */
let clear_all = (~callback, ()): unit => {
  /* Clear legacy localStorage (safe to remove once all users upgraded) */
  try({
    let local_store =
      Js_of_ocaml.Dom_html.window##.localStorage
      |> Js_of_ocaml.Js.Optdef.get(_, () => assert(false));
    local_store##clear;
  }) {
  | _ => ()
  };
  let t = tab^;
  t.suspended = true;
  let failed = () =>
    if (t.suspended) {
      t.suspended = false;
      clear_failed();
    };
  let remaining = ref(2);
  let on_done = () => {
    decr(remaining);
    if (remaining^ == 0) {
      callback();
    };
  };
  clear_kv(~failed, on_done);
  clear_table(~failed, log_store, on_done);
};
