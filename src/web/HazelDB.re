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
  /* A blocked open may throw synchronously. Ezjs_idb can both
     report the exception and rethrow it while installing handlers. */
  let reported = ref(false);
  let error = () =>
    if (! reported^) {
      reported := true;
      failed();
      print_endline("ERROR: HazelDB.open");
    };
  let upgrade = (db: db, e: db_upgrade): unit =>
    if (e.new_version >= 1 && e.old_version == 0) {
      ignore(IDBStore.create(db, log_table));
      ignore(IDBStore.create(db, kv_table));
    };
  try(openDB(~upgrade, ~error=_ => error(), ~version=1, db_name, f)) {
  | _ => error()
  };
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
  mutable queue: list(batch),
  journaling: bool,
  mutable entries: list(string),
  mutable recovered: list(batch),
  mutable suspended: bool,
  mutable warned: bool,
};

let new_tab = () => {
  cache: KV.empty,
  committed: KV.empty,
  staged: None,
  writing: KV.empty,
  queue: [],
  journaling: false,
  entries: [],
  recovered: [],
  suspended: false,
  warned: false,
};

let tab = ref(new_tab());
let kv_get = key => KV.find(tab^.cache, key);
let kv_committed = key => KV.find(tab^.committed, key);
let kv_keys = () => KV.keys(tab^.cache);
let journaling = () => tab^.journaling;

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

/* Sharing the list is not a dependency. Each transaction merges
   its own changes into the list it finds, including on replay. */
let touches = (a, b) =>
  KV.existsi(a, ~f=(~key, ~data) =>
    Option.is_none(data.reconcile)
    && (KV.mem(b, key) || Option.exists(data.guard, ~f=KV.mem(b)))
  );
let related = (a, b) => touches(a, b) || touches(b, a);
/* Keep the initial list and compose consecutive changes. Across an
   independent save use the newer base, so a combined write of b, c, b
   does not publish c if the save of c failed. */
let overlay = (~key as _, old, next) =>
  switch (old.reconcile, next.reconcile) {
  | (Some((before, _)), Some((base, f)))
      when Option.is_none(before) || same(old.value, base) => {
      ...next,
      reconcile: Some((before, f)),
    }
  | _ => next
  };
let enqueue = (~writing=KV.empty, queue, changes) =>
  if (!KV.exists(changes, ~f=writes)) {
    queue;
  } else {
    let (same, other) =
      List.partition_tf(queue, ~f=old =>
        !phys_equal(old, writing) && related(changes, old)
      );
    other
    @ [
      List.fold_right(same, ~init=changes, ~f=(old, next) =>
        KV.add_all(old, next, ~combine=overlay)
      ),
    ];
  };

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
        | (Some(_), Some((before, merge))) =>
          get(
            key,
            found => {
              let value = merge(~writing=KV.mem(changes), before, found);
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

/* A journal entry written to localStorage may be read by another tab
   at any time before it is removed, and that replay transaction may
   commit even after removal. Remember its concrete writes until this
   tab commits superseding writes for them. */
let concrete = batch =>
  KV.filter(batch, ~f=data => Option.is_none(data.reconcile));
let same_values = (a, b) =>
  KV.equal((x, y) => same(x.value, y.value), a, b);
let matches_view = (batch, view) =>
  KV.for_alli(batch, ~f=(~key, ~data) =>
    same(data.value, KV.find(view, key))
  );
let record_recovered = (t, changes) => {
  let batch = concrete(changes);
  if (!KV.is_empty(batch)
      && !matches_view(batch, t.committed)
      && !List.exists(t.recovered, ~f=same_values(batch))) {
    t.recovered = t.recovered @ [batch];
  };
};
/* Retire recovered entries whose live keys have been superseded by this
   commit. A guarded companion (such as a conversation guarding a program)
   does not supersede keys the transaction did not write. */
let retire = (committed, cache, written, recovered) =>
  List.filter_map(
    recovered,
    ~f=c => {
      let superseded =
        KV.fold(written, ~init=String.Set.empty, ~f=(~key, ~data, acc) =>
          if (Option.is_some(data.reconcile)) {
            acc;
          } else {
            let acc = Set.add(acc, key);
            if (KV.mem(c, key)) {
              Option.fold(data.dependencies, ~init=acc, ~f=(acc, deps) =>
                List.fold(deps(), ~init=acc, ~f=Set.add)
              );
            } else {
              acc;
            };
          }
        );
      let left =
        KV.filteri(c, ~f=(~key, ~data) =>
          Option.is_none(data.reconcile) && !Set.mem(superseded, key)
        );
      /* Drop keys created only by this entry once every key it shared with
         committed or cached state has been superseded. */
      let live =
        KV.existsi(left, ~f=(~key, ~data) =>
          Option.is_none(data.value)
          || KV.mem(committed, key)
          || KV.mem(cache, key)
        );
      live ? Some(left) : None;
    },
  );

/* One ordered queue. Try each batch once per pass, leaving refused
   batches in place for the next save. A subsequent save can replace
   a waiting batch but never the one already in flight. */
let rec flush = (t, pending) =>
  switch (pending) {
  | [changes, ..._] when KV.is_empty(t.writing) =>
    /* A later save may remove pieces from the cache before open returns. */
    let view = t.cache;
    let written = ref(changes);
    t.writing = changes;
    let current = () => phys_equal(t.writing, changes);
    let finish = ok =>
      if (current()) {
        t.writing = KV.empty;
        let (earlier, rest) =
          List.split_while(t.queue, ~f=b => !phys_equal(b, changes));
        let later = List.tl_exn(rest);
        /* A later edit of the same keys may reuse writes that just failed. */
        let retry = !ok && List.exists(later, ~f=related(changes));
        let ready =
          retry
            ? List.fold(later, ~init=[changes], ~f=(q, b) => enqueue(q, b))
            : later;
        t.queue = earlier @ (ok || retry ? ready : [changes, ...ready]);
        if (ok) {
          t.committed = apply(t.committed, written^);
          t.recovered = retire(t.committed, t.cache, written^, t.recovered);
        };
        flush(t, ready);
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
        t.queue = enqueue(~writing=t.writing, t.queue, changes);
        if (!t.journaling) {
          /* An editor update can still call save_left after pagehide.
             Only a save on the visible page supersedes the journal. */
          if (!List.is_empty(t.entries)
              && !KV.is_empty(changes)
              && !Util.JsUtil.page_hidden()) {
            drop_entries(t);
          };
          flush(t, t.queue);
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
  } else if (KV.is_empty(t.writing) && !List.is_empty(t.queue)) {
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

let encode_patch = (views, changes) => {
  let (entries, lists) =
    KV.to_alist(changes)
    |> List.partition_map(~f=((key, data)) =>
         switch (data.value, data.reconcile) {
         | (Some(v), Some((before, _))) => Second((key, before, v))
         | (Some(_), None)
         | (None, None | Some(_)) => First((key, data.value))
         }
       );
  let bases =
    List.map(views, ~f=fingerprint(entries))
    |> List.dedup_and_sort(~compare=String.compare);
  Sexplib.Sexp.to_string(
    sexp_of_patch({
      bases,
      entries,
      lists,
    }),
  )
  |> Js.string;
};

let kv_journal = save => {
  let t = tab^;
  /* The final save sees the page's cache, but its changes and the
     editor's gates must not advance if the tab becomes visible again. */
  let queue = List.fold(t.queue, ~init=[], ~f=(q, b) => enqueue(q, b));
  let snapshot = {
    ...t,
    queue,
    writing: KV.empty,
    journaling: true,
  };
  Ref.set_temporarily(tab, snapshot, ~f=save);
  /* Write every key of a previously journaled entry again, so that the
     patch gives this page's state whether or not that entry replayed. */
  List.iter(
    snapshot.recovered,
    ~f=recovered => {
      let again =
        KV.filter_mapi(recovered, ~f=(~key, ~data) =>
          Option.is_some(data.reconcile)
            ? None
            : Some({
                value: KV.find(snapshot.cache, key),
                dependencies: None,
                guard: None,
                reconcile: None,
              })
        );
      snapshot.queue = enqueue(snapshot.queue, again);
    },
  );
  drop_entries(t);
  Option.iter(
    local_storage(),
    ~f=ls => {
      /* The open transaction and its successors can still commit. */
      let base_views = [t.committed, apply(t.committed, t.writing), t.cache];
      /* Any earlier journal entry (or sequence of them) may have been
         replayed before or after the open transactions. */
      let after = view => {
        let (_, prefixes) =
          List.fold(
            t.recovered,
            ~init=(view, []),
            ~f=((acc, out), r) => {
              let next = apply(acc, r);
              (next, [next, ...out]);
            },
          );
        prefixes @ List.map(t.recovered, ~f=apply(view));
      };
      let views =
        List.is_empty(t.recovered)
          ? base_views
          : base_views
            @ List.concat_map(base_views, ~f=after)
            @ List.concat_map(after(t.committed), ~f=first =>
                [
                  apply(first, t.writing),
                  List.fold(t.queue, ~init=first, ~f=apply),
                ]
              );
      /* localStorage does not guarantee enumeration order. */
      let group = journal_prefix ++ Util.Id.to_string(Util.Id.mk());
      List.iteri(
        snapshot.queue,
        ~f=(i, changes) => {
          let key = group ++ Printf.sprintf(" %08d", i);
          let put = s => ls##setItem(Js.string(key), s);
          let s = encode_patch(views, changes);
          try({
            let stored =
              try(
                {
                  put(s);
                  true;
                }
              ) {
              | _ =>
                try(
                  {
                    put(journal_string(~pack=true, s));
                    true;
                  }
                ) {
                /* A marker survives even if the browser suppresses alerts. */
                | _ =>
                  put(Js.string(""));
                  false;
                }
              };
            t.entries = [key, ...t.entries];
            if (stored) {
              record_recovered(t, changes);
            };
          }) {
          | _ => warn(t)
          };
        },
      );
    },
  );
};

let journal_items = ls =>
  List.init(ls##.length, ~f=i => Js.Opt.to_option(ls##key(i)))
  |> List.filter_map(~f=k => Option.map(k, ~f=Js.to_string))
  |> List.filter(~f=String.is_prefix(~prefix=journal_prefix))
  |> List.sort(~compare=String.compare);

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
  t.recovered = [];
  t.writing = KV.empty;
  t.queue = [];
  t.cache = KV.empty;
  t.committed = KV.empty;
  clear_table(~failed?, kv_store, callback);
};
let kv_clear = (~callback=() => (), ()) => clear_kv(callback);

let restore_patch = (replay_list, view, text) => {
  let { bases, entries, lists } =
    journal_string(~pack=false, text)
    |> Js.to_string
    |> Sexplib.Sexp.of_string
    |> patch_of_sexp;
  if (!List.mem(bases, fingerprint(entries, view), ~equal=String.equal)) {
    None;
  } else {
    let writes = KV.of_list(entries);
    let get = KV.find(view);
    let merge = (out, (key, before, value)) => {
      let merged =
        replay_list(~get, ~writing=KV.mem(writes), key, before, value);
      same(get(key), Some(merged))
        ? out : KV.set(out, ~key, ~data=Some(merged));
    };
    let changes =
      List.fold(lists, ~init=writes, ~f=merge)
      |> KV.filteri(~f=(~key, ~data) => !same(get(key), data));
    KV.is_empty(changes)
      ? None
      : Some(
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

/* Replay each independent patch in the transaction which checked
   its bases. Leave refused patches for a later startup. */
let kv_load_all = (~unreferenced, ~replay_list, callback) => {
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
      let sweep = (view, keys) =>
        List.fold(
          unreferenced(~get=KV.find(view), keys),
          ~init=view,
          ~f=(view, key) => {
            IDBStore.delete(st, IDBStore.K(key));
            KV.remove(view, key);
          },
        );
      let recover = (keys, values) => {
        let view = KV.of_list(List.zip_exn(keys, values));
        let rec next =
          fun
          | [] => ready(sweep(view, keys))
          | [(ls, key), ...rest] =>
            switch (Js.Opt.to_option(ls##getItem(key))) {
            | None => next(rest)
            | Some(text) =>
              if (text##.length == 0) {
                warn(~reopening=true, t);
              };
              switch (restore_patch(replay_list, view, text)) {
              | exception _
              | None =>
                ls##removeItem(key);
                next(rest);
              | Some(changes) =>
                let updated = apply(view, changes);
                let last = List.is_empty(rest);
                let updated =
                  last ? sweep(updated, KV.keys(updated)) : updated;
                let finish = ok => {
                  if (ok) {
                    ls##removeItem(key);
                  };
                  last ? ready(ok ? updated : view) : load(rest);
                };
                on_settle(
                  ~saving=t,
                  st,
                  ~aborted=() => finish(false),
                  () => finish(true),
                );
                queue_requests(t, st, view, changes, ref(changes));
              };
            };
        next(journal);
      };
      let error = _ => print_endline("ERROR: HazelDB.kv_load_all");
      /* Both bulk requests see the same key order and snapshot. */
      IDBStore.get_all_keys(~error, st, keys =>
        IDBStore.get_all(~error, st, recover(keys))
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
  /* If the KV clear aborts, dormant editors still need their old keys.
     The queue already includes the batch that was in progress. */
  let (cache, committed, queue, recovered) = (
    t.cache,
    t.committed,
    t.queue,
    t.recovered,
  );
  t.suspended = true;
  let remaining = ref(2);
  let ok = ref(true);
  let finish = success => {
    ok := ok^ && success;
    decr(remaining);
    if (remaining^ == 0) {
      if (ok^) {
        callback();
      } else {
        t.suspended = false;
        clear_failed();
      };
    };
  };
  let failed = () => {
    t.cache = cache;
    t.committed = committed;
    t.queue = queue;
    t.recovered = recovered;
    finish(false);
  };
  clear_kv(~failed, () => finish(true));
  clear_table(~failed=() => finish(false), log_store, () => finish(true));
};
