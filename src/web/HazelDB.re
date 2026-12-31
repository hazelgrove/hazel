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

let with_db = (f): unit => {
  let error = _: unit => print_endline("ERROR: HazelDB.open");
  let upgrade = (db: db, e: db_upgrade): unit =>
    if (e.new_version >= 1 && e.old_version == 0) {
      ignore(IDBStore.create(db, log_table));
      ignore(IDBStore.create(db, kv_table));
    };
  openDB(~upgrade, ~error, ~version=1, db_name, db => f(db));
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

/* What waits until the database holds all that was saved (when_all_saved). */
let waiting: ref(list(unit => unit)) = ref([]);

/* A write that failed leaves `committed` behind `cache` at its key. */
let run_waiting = (): unit =>
  if (!List.is_empty(waiting^)
      && pending_clears^ == 0
      && Util.Maps.StringMap.is_empty(pending^)
      && Util.Maps.StringMap.equal(String.equal, committed^, cache^)) {
    let fs = List.rev(waiting^);
    waiting := [];
    List.iter(fs, ~f=f => f());
  };

let when_all_saved = (f: unit => unit): unit => {
  waiting := [f, ...waiting^];
  run_waiting();
};

/* `committed` runs once the transaction commits; `aborted` if it fails. */
let on_settle =
    (st: IDBStore.store, ~aborted: unit => unit, committed: unit => unit)
    : unit => {
  st##.transaction##.oncomplete :=
    Ezjs_min.AOpt.def(Js_of_ocaml.Js.wrap_callback(_ => committed()));
  st##.transaction##.onabort :=
    Ezjs_min.AOpt.def(Js_of_ocaml.Js.wrap_callback(_ => aborted()));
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

let journal_set = (key: string, value: string): unit =>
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

let journal_drop = (key: string): unit =>
  if (Util.Maps.StringMap.mem(journaled^, key)) {
    journaled := Util.Maps.StringMap.remove(journaled^, key);
    Option.iter(local_storage(), ~f=ls =>
      ls##removeItem(Js_of_ocaml.Js.string(journal_prefix ++ key))
    );
  };

/* A write of `key` committed: rebase its journal entry, if any, onto the
   new value, or drop it once the database holds the journaled value and no
   later write or clear can still replace it. */
let kv_committed = (key: string, value: string): unit => {
  pend(key, -1);
  committed := Util.Maps.StringMap.set(committed^, ~key, ~data=value);
  switch (Util.Maps.StringMap.find(journaled^, key)) {
  | Some(v) when String.equal(v, value) && settled(key) => journal_drop(key)
  | Some(v) => journal_set(key, v)
  | None => ()
  };
  run_waiting();
};

/* A clear committed: entries journaled since it began were based on the
   values it removed, so rebase them onto the empty store. */
let kv_cleared = (): unit => {
  decr(pending_clears);
  committed := Util.Maps.StringMap.empty;
  Util.Maps.StringMap.iteri(journaled^, ~f=(~key, ~data) =>
    journal_set(key, data)
  );
};

/* === KV operations === */

/* A group of related keys needs one commit. Keep the synchronous cache
   and unload journal paths in kv_save, including for grouped writes. */
let put_all = writes => {
  List.iter(writes, ~f=((key, _)) => pend(key, 1));
  with_db(db => {
    let st = kv_store(db);
    on_settle(
      st,
      ~aborted=() => List.iter(writes, ~f=((key, _)) => pend(key, -1)),
      () => {
        List.iter(writes, ~f=((key, value)) => kv_committed(key, value))
      },
    );
    /* Request errors abort the transaction. A synchronous exception
       while queuing a put must also roll back the preceding puts. */
    try(
      List.iter(writes, ~f=((key, value)) =>
        IDBStore.put(~key, ~callback=_ => (), st, value)
      )
    ) {
    | Js_of_ocaml.Js_error.Exn(_) => st##.transaction##abort
    };
  });
};

let batch = ref(None);
let kv_transaction = save => {
  let writes = ref([]);
  Ref.set_temporarily(batch, Some(writes), ~f=save);
  if (!List.is_empty(writes^)) {
    put_all(List.rev(writes^));
  };
};

let kv_save = (key: string, value: string): unit =>
  if (saves_suspended^) {
    ();
  } else if (journaling^) {
    let same = m =>
      Option.equal(
        String.equal,
        Util.Maps.StringMap.find(m^, key),
        Some(value),
      );
    /* Committed, with no other write pending: nothing to journal, and an
       entry from an earlier leave would replay an undone edit. */
    if (same(committed) && same(cache) && settled(key)) {
      journal_drop(key);
    } else {
      journal_set(key, value);
    };
  } else {
    cache := Util.Maps.StringMap.set(cache^, ~key, ~data=value);
    journal_drop(key);
    switch (batch^) {
    | Some(writes) => writes := [(key, value), ...writes^]
    | None => put_all([(key, value)])
    };
  };

/* Runs `save` (which calls kv_save) with its writes going to the journal.
   Writes still on their way to the database go there first: the unload may
   drop them, and `save` need not cover their keys (it saves what is on
   screen, not a slide left just before). */
let kv_journal = (save: unit => unit): unit => {
  journaling := true;
  Fun.protect(
    () => {
      Util.Maps.StringMap.iter_keys(pending^, ~f=key =>
        Option.iter(Util.Maps.StringMap.find(cache^, key), ~f=kv_save(key))
      );
      save();
    },
    ~finally=() => journaling := false,
  );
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

let kv_get = (key: string): option(string) =>
  Util.Maps.StringMap.find(cache^, key);

let kv_clear = (~callback=() => (), ()): unit => {
  /* Any tab's pending entries would replay into the cleared store */
  Option.iter(local_storage(), ~f=ls =>
    List.iter(journal_items(ls), ~f=k =>
      ls##removeItem(Js_of_ocaml.Js.string(k))
    )
  );
  journaled := Util.Maps.StringMap.empty;
  cache := Util.Maps.StringMap.empty;
  incr(pending_clears);
  let error = _ => print_endline("ERROR: HazelDB.kv_clear");
  with_db(db => {
    let st = kv_store(db);
    on_settle(st, ~aborted=() => decr(pending_clears), kv_cleared);
    IDBStore.clear(~error, ~callback, st);
  });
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
        cache := Util.Maps.StringMap.of_list(pairs);
        committed := cache^;
        recover_journal();
        /* Hand back the recovered view, not the pre-recovery `pairs`. */
        callback(Util.Maps.StringMap.to_alist(cache^));
      },
    );
  });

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
