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

type change = {
  value: option(string),
  dependencies: option(unit => list(string)),
  guard: option(string),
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
let kv_keys = () => KV.keys(tab^.cache);
let journaling = () => Option.is_some(tab^.journal);

let warn = t =>
  if (!t.warned) {
    t.warned = true;
    Util.JsUtil.alert(
      "Hazel could not save your latest changes in this browser. Export your work before closing the page and check the available storage.",
    );
  };

let on_settle =
    (t, st: IDBStore.store, ~aborted: unit => unit, committed: unit => unit) => {
  st##.transaction##.oncomplete :=
    Ezjs_min.AOpt.def(Js.wrap_callback(_ => committed()));
  st##.transaction##.onabort :=
    Ezjs_min.AOpt.def(
      Js.wrap_callback(_ => {
        aborted();
        if (Ezjs_min.AOpt.test(st##.transaction##.error)) {
          warn(t);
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
let touches = (a, b) =>
  KV.existsi(a, ~f=(~key, ~data) =>
    KV.mem(b, key) || Option.exists(data.guard, ~f=KV.mem(b))
  );
let related = (a, b) => touches(a, b) || touches(b, a);
let enqueue = (queue, changes) =>
  if (KV.is_empty(changes)) {
    queue;
  } else {
    let (same, other) = List.partition_tf(queue, ~f=related(changes));
    let overlay = (old, next) =>
      KV.add_all(old, next, ~combine=(~key as _, _, v) => v);
    other @ [List.fold_right(same, ~init=changes, ~f=overlay)];
  };

let queue_requests = (t, st: IDBStore.store, view, changes) => {
  let safely = f =>
    try(f()) {
    | _ =>
      st##.transaction##abort;
      warn(t);
    };
  let put = (key, v) => IDBStore.put(~key, st, v);
  /* A different tab can have collected definitions this tab still uses.
     Read the old list before replacing it, in this same transaction. */
  let check = (key, keys) =>
    IDBStore.get(
      st,
      found =>
        safely(() =>
          if (!Option.equal(String.equal, found, KV.find(t.committed, key))) {
            List.iter(keys(), ~f=k =>
              if (!KV.mem(changes, k)) {
                put(k, KV.find_exn(view, k));
              }
            );
          }
        ),
      IDBStore.K(key),
    );
  safely(() =>
    KV.iteri(
      changes,
      ~f=(~key, ~data) => {
        Option.iter(data.dependencies, ~f=check(key));
        switch (data.value) {
        | Some(v) => put(key, v)
        | None => IDBStore.delete(st, IDBStore.K(key))
        };
      },
    )
  );
};

/* One transaction in flight. On abort, a later save of the same keys
   needs any changes it reused. Otherwise park the batch until the next
   save and let unrelated writes through now. A clear retires the queue. */
let rec flush = t =>
  switch (t.waiting) {
  | [changes, ...rest] when KV.is_empty(t.writing) =>
    /* A later save may remove pieces from the cache before open returns. */
    let view = t.cache;
    t.writing = changes;
    t.waiting = rest;
    let current = () => phys_equal(t.writing, changes);
    let finish = ok =>
      if (current()) {
        t.writing = KV.empty;
        if (ok) {
          t.committed = apply(t.committed, changes);
        } else if (List.exists(t.waiting, ~f=related(changes))) {
          t.waiting = List.fold(t.waiting, ~init=[changes], ~f=enqueue);
        } else {
          t.failed = [changes, ...t.failed];
        };
        flush(t);
      };
    let aborted = () => finish(false);
    with_db(~failed=aborted, db =>
      if (current()) {
        let st = kv_store(db);
        on_settle(t, st, ~aborted, () => finish(true));
        queue_requests(t, st, view, changes);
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
        | Some(queue) => t.journal = Some(enqueue(queue, changes))
        | None =>
          drop_entries(t);
          t.waiting = enqueue(t.waiting @ t.failed, changes);
          t.failed = [];
          flush(t);
        };
      };
    };
  };
};

let change = (~dependencies=?, ~guard=?, key, value) => {
  let t = tab^;
  if (!Option.equal(String.equal, KV.find(t.cache, key), value)) {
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
            },
          ),
        );
    });
  } else if (!List.is_empty(t.failed) || !List.is_empty(t.entries)) {
    kv_batch(() => ());
  };
};

let kv_remove = key => change(key, None);
let kv_save = (~dependencies=?, ~guard=?, key, value) =>
  change(~dependencies?, ~guard?, key, Some(value));

[@deriving sexp]
type patch = (
  list(string),
  list(string),
  list((string, option(string))),
);

/* Check a whole previous state, never a mixture of individually matching
   values. Include the unchanged companion key of a slide. */
let fingerprint = (guards, entries, view) =>
  List.map(guards @ List.map(entries, ~f=fst), ~f=k =>
    Option.value_map(KV.find(view, k), ~default="-", ~f=Stdlib.Digest.string)
  )
  |> String.concat(~sep=" ")
  |> Stdlib.Digest.string
  |> Stdlib.Digest.to_hex;

let kv_journal = save => {
  let t = tab^;
  let before = t.cache;
  let pending =
    List.fold(
      t.waiting @ t.failed,
      ~init=enqueue([], t.writing),
      ~f=enqueue,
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
              let entries = KV.to_alist(KV.map(changes, ~f=c => c.value));
              let guards = List.filter_map(KV.data(changes), ~f=c => c.guard);
              let bases = List.map(views, ~f=fingerprint(guards, entries));
              let text =
                Sexplib.Sexp.to_string(
                  sexp_of_patch((bases, guards, entries)),
                );
              let key = journal_prefix ++ Util.Id.to_string(Util.Id.mk());
              try(
                {
                  ls##setItem(Js.string(key), Js.string(text));
                  t.entries = [key, ...t.entries];
                }
              ) {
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

let kv_clear = (~callback=() => (), ()) => {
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
  with_db(db => IDBStore.clear(~callback, kv_store(db)));
};

/* Replay each independent patch in the very transaction which checked
   its bases. A refused patch remains for the next startup. A later patch
   still gets its own transaction, and the page sees only committed data. */
let kv_load_all = callback => {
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
            let rec next =
              fun
              | [] => ready(view)
              | [(ls, key), ...rest] =>
                switch (Js.Opt.to_option(ls##getItem(key))) {
                | None => next(rest)
                | Some(text) =>
                  let parse = () =>
                    patch_of_sexp(
                      Sexplib.Sexp.of_string(Js.to_string(text)),
                    );
                  switch (parse()) {
                  | (bases, guards, entries)
                      when
                        List.mem(
                          bases,
                          fingerprint(guards, entries, view),
                          ~equal=String.equal,
                        ) =>
                    let changes =
                      KV.of_list(entries)
                      |> KV.map(~f=value =>
                           {
                             value,
                             dependencies: None,
                             guard: None,
                           }
                         );
                    let finish = ok => {
                      if (ok) {
                        ls##removeItem(key);
                      };
                      if (List.is_empty(rest)) {
                        ready(ok ? apply(view, changes) : view);
                      } else {
                        load(rest);
                      };
                    };
                    on_settle(
                      t,
                      st,
                      ~aborted=() => finish(false),
                      () => finish(true),
                    );
                    queue_requests(t, st, view, changes);
                  | exception _
                  | _ =>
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

let log_clear = (~callback=() => (), ()): unit => {
  let error = _ => print_endline("ERROR: HazelDB.log_clear");
  with_db(db => IDBStore.clear(~error, ~callback, log_store(db)));
};

/* === Database-level operations === */

/* Clear all data from all tables and legacy localStorage.
   Used by "Reset Hazel". */
let clear_all = (~callback=() => (), ()): unit => {
  /* Clear legacy localStorage (safe to remove once all users upgraded) */
  try({
    let local_store =
      Js_of_ocaml.Dom_html.window##.localStorage
      |> Js_of_ocaml.Js.Optdef.get(_, () => assert(false));
    local_store##clear;
  }) {
  | _ => ()
  };
  tab^.suspended = true;
  let remaining = ref(2);
  let on_done = () => {
    decr(remaining);
    if (remaining^ == 0) {
      callback();
    };
  };
  kv_clear(~callback=on_done, ());
  log_clear(~callback=on_done, ());
};
