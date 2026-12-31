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

let with_db =
    (~error=() => print_endline("ERROR: HazelDB.open"), ~timeout_ms=?, f)
    : unit => {
  let upgrade = (db: db, e: db_upgrade): unit =>
    if (e.new_version >= 1 && e.old_version == 0) {
      ignore(IDBStore.create(db, log_table));
      ignore(IDBStore.create(db, kv_table));
    };
  /* An open can wait behind another tab's blocked upgrade without
     receiving a blocked event itself. Only time out the open. Once a
     transaction starts, its commit or abort decides the outcome. */
  let waiting = ref(true);
  let timer = ref(None);
  let once = callback =>
    if (waiting^) {
      waiting := false;
      Option.iter(timer^, ~f=id =>
        Js_of_ocaml.Dom_html.window##clearTimeout(id)
      );
      callback();
    };
  Option.iter(timeout_ms, ~f=ms => {
    Js_of_ocaml.(
      timer :=
        Some(
          Dom_html.window##setTimeout(
            Js.wrap_callback(() => once(error)),
            Js.float(ms),
          ),
        )
    )
  });
  let opened = (db: db) =>
    /* Closing lets existing transactions finish and releases this
       connection for upgrades. A late open starts no transaction. */
    Fun.protect(() => once(() => f(db)), ~finally=() => db##close);
  switch (
    Result.try_with(() =>
      openDB(~upgrade, ~error=_ => once(error), ~version=1, db_name, opened)
    )
  ) {
  | Ok () => ()
  | Error(_) => once(error)
  };
};

/* === In-memory cache (private) === */

let cache: ref(Util.Maps.StringMap.t(string)) =
  ref(Util.Maps.StringMap.empty);

/* What the database holds, as far as this tab knows: the values loaded,
   then each write once its transaction commits. A write can still be lost
   after `cache` has it (see the journal below). */
let committed: ref(Util.Maps.StringMap.t(string)) =
  ref(Util.Maps.StringMap.empty);

/* Writes queued but not yet committed or aborted, by key, and clears.
   Until a key has none, `committed` may not be what the database will end
   up holding. */
let pending: ref(Util.Maps.StringMap.t(int)) =
  ref(Util.Maps.StringMap.empty);
let pending_clears = ref(0);

let pend = (key: string, d: int): unit =>
  pending :=
    Util.Maps.StringMap.change(
      pending^,
      key,
      ~f=n => {
        let n = Option.value(n, ~default=0) + d;
        n > 0 ? Some(n) : None;
      },
    );

let settled = (key: string): bool =>
  pending_clears^ == 0 && !Util.Maps.StringMap.mem(pending^, key);

/* A matching value is safe only when no older write or clear can
   still replace it. A failed save differs even after the queue drains. */
let known_committed = (key, value) =>
  settled(key)
  && Option.exists(
       Util.Maps.StringMap.find(committed^, key),
       ~f=String.equal(value),
     );

/* `committed` runs once the transaction commits; `aborted` if it fails. */
let on_settle =
    (
      tx: Ezjs_min.t(Types.iDBTransaction),
      ~aborted: unit => unit,
      committed: unit => unit,
    )
    : unit => {
  tx##.oncomplete :=
    Ezjs_min.AOpt.def(Js_of_ocaml.Js.wrap_callback(_ => committed()));
  tx##.onabort :=
    Ezjs_min.AOpt.def(Js_of_ocaml.Js.wrap_callback(_ => aborted()));
};

/* Until a recovery copy commits, any transaction replacing the damaged key
   must make its own copy atomically. An unload journal replay could also
   replace it, so defer that journal entry until the copy is durable. */
type recovery = {
  data: string,
  name: int => string,
  saved: string => unit,
  mutable on_leave: option(unit => unit),
};
let recovering: ref(Util.Maps.StringMap.t(recovery)) =
  ref(Util.Maps.StringMap.empty);

/* An import uses the same writers as an edit, but all their requests
   must be submitted together, before the transaction can commit. */
type write = {
  replaces: string => bool,
  table: string,
  queue: IDBStore.store => unit,
  committed: unit => unit,
};

let finish_copy = (key, copy, destination) =>
  if (Option.exists(
        Util.Maps.StringMap.find(recovering^, key),
        ~f=phys_equal(copy),
      )) {
    recovering := Util.Maps.StringMap.remove(recovering^, key);
    let (name, added) = Option.value_exn(destination^);
    cache := Util.Maps.StringMap.set(cache^, ~key=name, ~data=copy.data);
    committed :=
      Util.Maps.StringMap.set(committed^, ~key=name, ~data=copy.data);
    Option.iter(copy.on_leave, ~f=f => f());
    if (added) {
      copy.saved(name);
    };
  };

/* Probe and add in this read-write transaction. Concurrent tabs see one
   another's commits, and retrying the same copy consumes no extra slot. */
let copy_write = (key, copy) => {
  let destination = ref(None);
  let queue = st => {
    let rec probe = n => {
      let name = copy.name(n);
      IDBStore.get(
        st,
        value =>
          switch (value) {
          | Some(old) when !String.equal(old, copy.data) => probe(n + 1)
          | Some(_) => destination := Some((name, false))
          | None =>
            IDBStore.add(~key=name, st, copy.data);
            destination := Some((name, true));
          },
        K(name),
      );
    };
    probe(1);
  };
  {
    table: kv_table,
    replaces: _ => false,
    queue,
    committed: () => finish_copy(key, copy, destination),
  };
};

let run_writes = (~failed, ~finished=() => (), ~timeout_ms=?, writes) => {
  let copies =
    Util.Maps.StringMap.to_alist(recovering^)
    |> List.filter_map(~f=((key, copy)) =>
         List.exists(writes, ~f=w => w.replaces(key))
           ? Some(copy_write(key, copy)) : None
       );
  let writes = writes @ copies;
  let tables =
    List.map(writes, ~f=w => w.table)
    |> List.dedup_and_sort(~compare=String.compare)
    |> List.map(~f=Js_of_ocaml.Js.string)
    |> Array.of_list
    |> Js_of_ocaml.Js.array;
  with_db(~error=failed, ~timeout_ms?, db =>
    switch (
      Result.try_with(() =>
        db##transaction(tables, Ezjs_min.AOpt.def(str_of_mode(READWRITE)))
      )
    ) {
    | Error(_) => failed()
    | Ok(tx) =>
      on_settle(
        tx,
        ~aborted=failed,
        () => {
          List.iter(writes, ~f=w => w.committed());
          finished();
        },
      );
      /* A failed request aborts IndexedDB automatically. A synchronous
         exception while queuing requests requires an explicit abort. */
      try(
        List.iter(writes, ~f=w =>
          w.queue(tx##objectStore(Js_of_ocaml.Js.string(w.table)))
        )
      ) {
      | _ => tx##abort
      };
    }
  );
};

type batch = {
  mutable writes: list(write),
  mutable notices: list(unit => unit),
};

let collecting: ref(option(batch)) = ref(None);

let after_import = notify =>
  switch (collecting^) {
  | None => notify()
  | Some(batch) => batch.notices = [notify, ...batch.notices]
  };

let schedule = (~failed, ~committed, ~replaces=_ => false, table, queue) => {
  let write = {
    replaces,
    table,
    queue,
    committed,
  };
  switch (collecting^) {
  | None => run_writes(~failed, [write])
  | Some(batch) => batch.writes = [write, ...batch.writes]
  };
};

let kv_preserve = (~name, ~saved, ~failed, key, data) => {
  let copy = {
    data,
    name,
    saved,
    on_leave: None,
  };
  switch (Util.Maps.StringMap.find(recovering^, key)) {
  | Some(previous) when String.equal(data, previous.data) => ()
  | Some(_)
  | None =>
    recovering := Util.Maps.StringMap.set(recovering^, ~key, ~data=copy);
    run_writes(~failed, [copy_write(key, copy)]);
  };
};

let with_import = (~failed, ~finished, write) =>
  switch (collecting^) {
  | Some(_) => write() /* Nested sections join the enclosing transaction. */
  | None =>
    let batch = {
      writes: [],
      notices: [],
    };
    collecting := Some(batch);
    let result = Result.try_with(write);
    collecting := None;
    let finished = () => {
      List.iter(List.rev(batch.notices), ~f=notify => notify());
      finished();
    };
    switch (result, batch.writes) {
    | (Error(_), _) => failed() /* No requests have been submitted yet. */
    | (Ok (), []) => finished()
    | (Ok (), [_, ..._] as writes) =>
      run_writes(~failed, ~finished, ~timeout_ms=15000., List.rev(writes))
    };
  };

/* Set by clear_all, which every caller follows with a reload: a later
   save (the autosave alarm, the page-leave flush) would undo the reset. */
let saves_suspended = ref(false);

/* === Unload journal ===
   Chrome drops IndexedDB writes made while the page unloads, so the
   page-leave flush (kv_journal) writes the entries that changed since the
   last save to localStorage, which is synchronous; the next load moves
   them into the database. A normal save of a key drops its entry.
   Entries are scoped to this build's database (db_name, then a space,
   which a git branch name can't contain), so builds of other branches
   sharing this origin's localStorage never replay each other's state.
   Only saves the database may not hold yet are journaled; a clear drops
   every entry instead (kv_clear).
   Each entry records a digest of the key's last committed value (its
   base), and is replayed only if the database still holds that base:
   another tab of this build may have saved a newer value since. The base
   is the committed value, not the cached one, because the autosave just
   before a leave is the write most likely to be lost. */

let journal_prefix = "hazel-unsaved:" ++ db_name ++ " ";
let journaling = ref(false);
/* Journaled values by key */
let journaled: ref(Util.Maps.StringMap.t(string)) =
  ref(Util.Maps.StringMap.empty);

/* Reading window.localStorage throws where storage is blocked (e.g. a
   SecurityError with site data disabled); journaling is then off. */
let local_storage = () =>
  try(
    Js_of_ocaml.Js.Optdef.to_option(
      Js_of_ocaml.Dom_html.window##.localStorage,
    )
  ) {
  | _ => None
  };

/* A digest, not the base itself: values are whole serialized pages, and
   localStorage holds a few megabytes. */
let journal_base = (base: option(string)): string =>
  switch (base) {
  | Some(b) => Stdlib.Digest.(to_hex(string(b)))
  | None => "none"
  };

let journal_entry = (~base: option(string), value: string): string =>
  journal_base(base) ++ "\n" ++ value;

let journal_write = (key: string, value: string): unit =>
  switch (local_storage()) {
  | Some(ls) =>
    let jk = Js_of_ocaml.Js.string(journal_prefix ++ key);
    let entry =
      journal_entry(~base=Util.Maps.StringMap.find(committed^, key), value);
    try(
      {
        ls##setItem(jk, Js_of_ocaml.Js.string(entry));
        journaled := Util.Maps.StringMap.set(journaled^, ~key, ~data=value);
      }
    ) {
    | _ =>
      /* Over quota: best effort, but don't leave an older journaled value
         to be replayed over newer data in the database. */
      journaled := Util.Maps.StringMap.remove(journaled^, key);
      try(ls##removeItem(jk)) {
      | _ => ()
      };
    };
  | None => ()
  };

let journal_set = (key, value) =>
  switch (Util.Maps.StringMap.find(recovering^, key)) {
  | Some(copy) => copy.on_leave = Some(() => journal_write(key, value))
  | None => journal_write(key, value)
  };

let journal_drop = (key: string): unit => {
  Option.iter(Util.Maps.StringMap.find(recovering^, key), ~f=copy =>
    copy.on_leave = None
  );
  if (Util.Maps.StringMap.mem(journaled^, key)) {
    journaled := Util.Maps.StringMap.remove(journaled^, key);
    Option.iter(local_storage(), ~f=ls =>
      ls##removeItem(Js_of_ocaml.Js.string(journal_prefix ++ key))
    );
  };
};

/* A live undo or a completed write can make an older entry obsolete. */
let journal_update = (key, value) =>
  if (known_committed(key, value)) {
    journal_drop(key);
  } else {
    journal_set(key, value);
  };

/* An edit is visible immediately, even if its save fails. A file belongs
   to the store only when the entire transaction has committed. At that
   point its keys replace any journal entries left by the old page. */
let publish = (key, value) => {
  cache := Util.Maps.StringMap.set(cache^, ~key, ~data=value);
  journal_drop(key);
};

/* A write of `key` committed: rebase its journal entry, if any, onto the
   new value, or drop it once the database holds the journaled value and no
   later write or clear can still replace it. */
let kv_committed = (~importing=false, key: string, value: string): unit => {
  if (importing) {
    if (! saves_suspended^) {
      publish(key, value);
    };
  } else {
    pend(key, -1);
  };
  committed := Util.Maps.StringMap.set(committed^, ~key, ~data=value);
  Option.iter(
    Util.Maps.StringMap.find(journaled^, key),
    ~f=journal_update(key),
  );
};

/* Rebase journal entries written during a clear onto what it kept. */
let kv_cleared = (~keep=_ => false, ()) => {
  decr(pending_clears);
  committed := Util.Maps.StringMap.filter_keys(committed^, ~f=keep);
  Util.Maps.StringMap.iteri(journaled^, ~f=(~key, ~data) =>
    journal_set(key, data)
  );
};

let kv_save = (key: string, value: string): unit =>
  if (saves_suspended^) {
    ();
  } else if (journaling^) {
    journal_update(key, value);
  } else {
    let importing = Option.is_some(collecting^);
    if (!importing) {
      publish(key, value);
      pend(key, 1);
    };
    let failed = () => {
      pend(key, -1);
      print_endline("Could not save " ++ key);
    };
    schedule(
      ~failed,
      ~replaces=String.equal(key),
      ~committed=() => kv_committed(~importing, key, value),
      kv_table,
      st => IDBStore.put(~key, st, value),
    );
  };

/* Include off-screen edits even after a failed save. The live page goes
   last because it may have changed again since the last cached save. */
let kv_journal = (save: unit => unit): unit =>
  if (! saves_suspended^) {
    Util.Maps.StringMap.iteri(cache^, ~f=(~key, ~data) =>
      if (!known_committed(key, data)) {
        journal_set(key, data);
      }
    );
    journaling := true;
    Fun.protect(save, ~finally=() => journaling := false);
  };

/* This build's journal entries, as localStorage keys. A snapshot: removing
   items shifts localStorage indices. */
let journal_items = ls =>
  List.init(ls##.length, ~f=i => Js_of_ocaml.Js.Opt.to_option(ls##key(i)))
  |> List.filter_map(~f=k => Option.map(k, ~f=Js_of_ocaml.Js.to_string))
  |> List.filter(~f=String.is_prefix(~prefix=journal_prefix));

/* Moves a previous page's journal into the cache and the database, dropping
   entries whose base the database no longer holds. A replayed entry stays in
   localStorage until its write commits (kv_committed drops it), so a reload
   during startup, before the page-leave flush is set up, doesn't lose it. */
let recover_journal = (): unit =>
  switch (local_storage()) {
  | None => ()
  | Some(ls) =>
    let n = String.length(journal_prefix);
    journal_items(ls)
    |> List.iter(~f=k => {
         let jk = Js_of_ocaml.Js.string(k);
         let key = String.sub(k, ~pos=n, ~len=String.length(k) - n);
         let base = journal_base(Util.Maps.StringMap.find(committed^, key));
         Js_of_ocaml.Js.Opt.iter(ls##getItem(jk), entry =>
           switch (String.lsplit2(Js_of_ocaml.Js.to_string(entry), ~on='\n')) {
           | Some((entry_base, value)) when String.equal(entry_base, base) =>
             kv_save(key, value);
             /* Kept, with the same base, until the write commits */
             journal_set(key, value);
           | Some(_)
           | None => ls##removeItem(jk)
           }
         );
       });
  };

let kv_keys = () => Util.Maps.StringMap.keys(cache^);

let kv_get = (key: string): option(string) =>
  Util.Maps.StringMap.find(cache^, key);

let kv_clear =
    (
      ~callback=() => (),
      ~keep=?,
      ~failed=() => print_endline("ERROR: HazelDB.kv_clear"),
      (),
    )
    : unit => {
  let retained = Option.value(keep, ~default=_ => false);
  /* A reset discards everything. Replay keeps copies but cancels any
     deferred journal write for the page it is clearing. */
  switch (keep) {
  | None => recovering := Util.Maps.StringMap.empty
  | Some(keep) =>
    Util.Maps.StringMap.iteri(recovering^, ~f=(~key, ~data) =>
      if (!keep(key)) {
        data.on_leave = None;
      }
    )
  };
  Option.iter(local_storage(), ~f=ls =>
    List.iter(journal_items(ls), ~f=k =>
      if (!retained(String.drop_prefix(k, String.length(journal_prefix)))) {
        ls##removeItem(Js_of_ocaml.Js.string(k));
      }
    )
  );
  journaled := Util.Maps.StringMap.filter_keys(journaled^, ~f=retained);
  cache := Util.Maps.StringMap.filter_keys(cache^, ~f=retained);
  incr(pending_clears);
  schedule(
    ~replaces=key => !retained(key),
    ~failed=
      () => {
        decr(pending_clears);
        failed();
      },
    ~committed=
      () => {
        kv_cleared(~keep=retained, ());
        callback();
      },
    kv_table,
    st =>
      switch (keep) {
      | None => IDBStore.clear(st)
      | Some(keep) =>
        /* Another tab may have added a recovery copy since this tab loaded.
           Delete only live keys, using the database's own view of them. */
        IDBStore.get_all_keys(st, keys =>
          List.iter(keys, ~f=key =>
            if (!keep(key)) {
              IDBStore.delete(st, K(key));
            }
          )
        )
      },
  );
};

/* Load all KV entries at once via cursor fold. Populates the cache
   and returns the pairs to the callback. Called once at startup. */
let kv_load_all = (callback: list((string, string)) => unit): unit =>
  with_db(db => {
    let error = _ => print_endline("ERROR: HazelDB.kv_load_all");
    IDBStore.fold(
      ~error,
      kv_store(db),
      (key, value, acc) => [(key, value), ...acc],
      [],
      pairs => {
        committed := Util.Maps.StringMap.of_list(pairs);
        cache := committed^;
        recover_journal();
        /* Hand back the recovered view, not the pre-recovery `pairs`. */
        callback(Util.Maps.StringMap.to_alist(cache^));
      },
    );
  });

/* === Log operations === */

/* Timestamps are payload, never keys. The dense positions of a replacement
   and subsequent appends sort in insertion order, including equal times.
   Start above digits so appends follow any numeric keys already present. */
let log_entry = (st, index, value) =>
  IDBStore.add(~key=Printf.sprintf(":%010d", index), st, value);

/* Count and append in one read-write transaction. A concurrent append
   or replacement cannot take this position in between. */
let log_append = (~failed, ~committed, value) =>
  schedule(~failed, ~committed, log_table, st =>
    IDBStore.count(st, n => log_entry(st, n, value))
  );

let log_replace = (~failed, ~committed, entries) =>
  schedule(
    ~failed,
    ~committed,
    log_table,
    st => {
      IDBStore.clear(st);
      List.iteri(entries, ~f=log_entry(st));
    },
  );

let log_get_all = (f: list(string) => unit): unit => {
  let error = _ => print_endline("ERROR: HazelDB.log_get_all");
  with_db(db => IDBStore.get_all(~error, log_store(db), f));
};

let log_clear = (~callback=() => (), ()): unit =>
  log_replace(
    ~failed=() => print_endline("ERROR: HazelDB.log_clear"),
    ~committed=callback,
    [],
  );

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
  saves_suspended := true;
  cache := Util.Maps.StringMap.empty;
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
