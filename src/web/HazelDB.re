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

/* A batch is a small overlay on the cache. Keep one transaction in flight
   and coalesce later changes by key. If it aborts the next flush still has
   every write it depended on, including those the editor now skips. */
module KV = Util.Maps.StringMap;
type change = {
  value: option(string),
  dependencies: option(unit => list(string)),
  guard: option(string),
};
type batch = KV.t(change);
let writing: ref(batch) = ref(KV.empty);
let waiting: ref(batch) = ref(KV.empty);
let staged: ref(option(batch)) = ref(None);
let final_batch: ref(batch) = ref(KV.empty);

let overlay = (a, b) =>
  KV.is_empty(a)
    ? b
    : KV.is_empty(b) ? a : KV.add_all(a, b, ~combine=(~key as _, _, v) => v);
let apply = (view, changes) =>
  KV.fold(changes, ~init=view, ~f=(~key, ~data, view) =>
    KV.change(view, key, ~f=_ => data.value)
  );

let rec flush = (~store=?, ~replay=?, ()) =>
  if (KV.is_empty(writing^) && !KV.is_empty(waiting^)) {
    let changes = waiting^;
    let view = cache^;
    writing := changes;
    waiting := KV.empty;
    let aborted = () =>
      if (phys_equal(writing^, changes)) {
        writing := KV.empty;
        switch (replay) {
        /* The next startup must recheck the bases. A blind retry
           could overwrite another tab or refer to items it removed. */
        | Some(finish) => finish(false)
        | None =>
          let more = !KV.is_empty(waiting^);
          waiting := overlay(changes, waiting^);
          if (more) {
            flush();
          };
        };
      };
    let start = (st: IDBStore.store) => {
      on_settle(st, ~aborted, () =>
        if (phys_equal(writing^, changes)) {
          committed := apply(committed^, changes);
          writing := KV.empty;
          Option.iter(replay, ~f=finish => finish(true));
          flush();
        }
      );
      let put = (key, v) => IDBStore.put(~key, st, v);
      /* A different tab can have replaced a list and collected items
         this tab is reusing. Read the old list before replacing it, in
         the same transaction. Only on a mismatch restore those items. */
      let check = (key, keys) =>
        IDBStore.get(
          st,
          found =>
            if (!Option.equal(String.equal, found, KV.find(committed^, key))) {
              List.iter(keys(), ~f=k =>
                if (!KV.mem(changes, k)) {
                  put(k, KV.find_exn(view, k));
                }
              );
            },
          IDBStore.K(key),
        );
      /* A synchronous exception while queuing requests must abort too. */
      try(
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
      ) {
      | _ => st##.transaction##abort
      };
    };
    switch (store) {
    | Some(st) => start(st)
    | None => with_db(~failed=aborted, db => start(kv_store(db)))
    };
  };

/* One setItem for all outstanding batches, including deletions. A tab
   replaces only its own entry on a second hide. Nothing else uses keys
   in this namespace. */
let batch_prefix = journal_prefix ++ "@batch ";
let batch_key =
  lazy(
    Js_of_ocaml.Js.string(batch_prefix ++ Util.Id.to_string(Util.Id.mk()))
  );
let has_entry = ref(false);
let drop_batch = () =>
  if (has_entry^) {
    has_entry := false;
    Option.iter(local_storage(), ~f=ls =>
      ls##removeItem(Lazy.force(batch_key))
    );
  };

[@deriving sexp]
type patch = (
  list(string),
  list(string),
  list((string, option(string))),
);

/* A digest of the old values in patch order. The database may have
   committed either outstanding transaction after the page stopped
   running callbacks. Accept only a whole such snapshot, never a mixture
   of bases that match key by key. */
let fingerprint = (guards, entries, view) =>
  List.map(guards @ List.map(entries, ~f=fst), ~f=k =>
    journal_base(KV.find(view, k))
  )
  |> String.concat(~sep=" ")
  |> Stdlib.Digest.string
  |> Stdlib.Digest.to_hex;

let journal_batch = () => {
  let changes = overlay(overlay(writing^, waiting^), final_batch^);
  final_batch := KV.empty;
  if (KV.is_empty(changes)) {
    drop_batch();
  } else {
    Option.iter(
      local_storage(),
      ~f=ls => {
        let entries = KV.to_alist(KV.map(changes, ~f=c => c.value));
        /* Check the other half of the slide even when it didn't change. */
        let guards = List.filter_map(KV.data(changes), ~f=c => c.guard);
        let base = Int.equal(pending_clears^, 0) ? committed^ : KV.empty;
        let bases =
          List.map(
            [base, apply(base, writing^), cache^],
            ~f=fingerprint(guards, entries),
          );
        let text =
          Sexplib.Sexp.to_string(sexp_of_patch((bases, guards, entries)));
        try(
          {
            ls##setItem(Lazy.force(batch_key), Js_of_ocaml.Js.string(text));
            has_entry := true;
          }
        ) {
        | _ => drop_batch()
        };
      },
    );
  };
};

let kv_batch = (f: unit => unit) =>
  if (! saves_suspended^) {
    switch (staged^) {
    | Some(_) => f()
    | None =>
      let before = cache^;
      staged := Some(KV.empty);
      switch (f()) {
      | exception exn =>
        cache := before;
        staged := None;
        raise(exn);
      | () =>
        let changes = Option.value_exn(staged^);
        staged := None;
        if (journaling^) {
          cache := before;
          final_batch := overlay(final_batch^, changes);
        } else {
          drop_batch();
          waiting := overlay(waiting^, changes);
          flush();
        };
      };
    };
  };

let change = (~dependencies=?, ~guard=?, key, value) =>
  if (!Option.equal(String.equal, KV.find(cache^, key), value)) {
    cache := KV.change(cache^, key, ~f=_ => value);
    staged :=
      Some(
        KV.set(
          Option.value_exn(staged^),
          ~key,
          ~data={
            value,
            dependencies,
            guard,
          },
        ),
      );
  };

let kv_remove = key => kv_batch(() => change(key, None));

let kv_save = (~dependencies=?, ~guard=?, key: string, value: string): unit =>
  if (saves_suspended^) {
    ();
  } else if (Option.is_some(staged^)) {
    change(~dependencies?, ~guard?, key, Some(value));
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
  } else if (Option.equal(String.equal, KV.find(cache^, key), Some(value))
             && (
               !settled(key)
               || Option.equal(
                    String.equal,
                    KV.find(committed^, key),
                    Some(value),
                  )
             )) {
    journal_drop(key);
  } else {
    cache := Util.Maps.StringMap.set(cache^, ~key, ~data=value);
    journal_drop(key);
    pend(key, 1);
    with_db(db => {
      let st = kv_store(db);
      on_settle(
        st,
        ~aborted=() => pend(key, -1),
        () => kv_committed(key, value),
      );
      IDBStore.put(~key, ~callback=_ => (), st, value);
    });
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
      journal_batch();
    },
    ~finally=
      () => {
        journaling := false;
        final_batch := KV.empty;
      },
  );
};

/* This build's journal entries, as localStorage keys. A snapshot: removing
   items shifts localStorage indices. */
let journal_items = ls =>
  List.init(ls##.length, ~f=i => Js_of_ocaml.Js.Opt.to_option(ls##key(i)))
  |> List.filter_map(~f=k => Option.map(k, ~f=Js_of_ocaml.Js.to_string))
  |> List.filter(~f=String.is_prefix(~prefix=journal_prefix));

/* Check the journal against the just-read snapshot. Queue all selected
   batches on the very transaction that took the snapshot. Entries stay
   until commit, including when the browser closes again during startup. */
let recover = (~store=?, ready) =>
  switch (local_storage()) {
  | None => ready()
  | Some(ls) =>
    let n = String.length(journal_prefix);
    let replayed = ref([]);
    let matched = ref(KV.empty);
    /* A still open tab can have hidden again since the read. */
    let consume = ((jk, text)) =>
      Js_of_ocaml.Js.Opt.iter(ls##getItem(jk), now =>
        if (String.equal(Js_of_ocaml.Js.to_string(now), text)) {
          ls##removeItem(jk);
        }
      );
    let batch = (jk, text) =>
      switch (patch_of_sexp(Sexplib.Sexp.of_string(text))) {
      | (bases, guards, entries)
          when
            List.mem(
              bases,
              fingerprint(guards, entries, apply(cache^, matched^)),
              ~equal=String.equal,
            ) =>
        let ops =
          KV.of_list(entries)
          |> KV.map(~f=value =>
               {
                 value,
                 dependencies: None,
                 guard: None,
               }
             );
        matched := overlay(matched^, ops);
        replayed := [(jk, text), ...replayed^];
      | exception _
      | _ => consume((jk, text))
      };
    journal_items(ls)
    |> List.iter(~f=k => {
         let jk = Js_of_ocaml.Js.string(k);
         Js_of_ocaml.Js.Opt.iter(
           ls##getItem(jk),
           entry => {
             let text = Js_of_ocaml.Js.to_string(entry);
             if (String.is_prefix(k, ~prefix=batch_prefix)) {
               batch(jk, text);
             } else {
               let key = String.drop_prefix(k, n);
               let base = journal_base(KV.find(committed^, key));
               switch (String.lsplit2(text, ~on='\n')) {
               | Some((entry_base, value))
                   when String.equal(entry_base, base) =>
                 kv_save(key, value);
                 journal_set(key, value);
               | Some(_)
               | None => ls##removeItem(jk)
               };
             };
           },
         );
       });
    if (KV.is_empty(matched^)) {
      ready();
    } else {
      /* Start the editor on the version that actually committed. */
      let replay = ok => {
        if (ok) {
          cache := apply(cache^, matched^);
          List.iter(replayed^, ~f=consume);
        };
        ready();
      };
      waiting := matched^;
      flush(~store?, ~replay, ());
    };
  };

let recover_journal = () => recover(() => ());

let kv_get = (key: string): option(string) =>
  Util.Maps.StringMap.find(cache^, key);

let kv_clear = (~callback=() => (), ()): unit => {
  /* Any tab's pending entries would replay into the cleared store */
  Option.iter(local_storage(), ~f=ls =>
    List.iter(journal_items(ls), ~f=k =>
      ls##removeItem(Js_of_ocaml.Js.string(k))
    )
  );
  has_entry := false;
  writing := KV.empty;
  waiting := KV.empty;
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

/* Both requests see the same key order and snapshot. A cursor costs
   a separate trip through the event loop per definition. */
let kv_load_all = (callback: list((string, string)) => unit): unit =>
  with_db(db => {
    let error = _ => print_endline("ERROR: HazelDB.kv_load_all");
    let st = kv_store(db);
    IDBStore.get_all_keys(~error, st, keys =>
      IDBStore.get_all(
        ~error,
        st,
        values => {
          cache := KV.of_list(List.zip_exn(keys, values));
          committed := cache^;
          recover(~store=st, () => callback(KV.to_alist(cache^)));
        },
      )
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
