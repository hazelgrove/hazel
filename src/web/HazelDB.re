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

/* Every newly written KV record carries a leading-NUL header:
     "\000" ++ writer ++ ":" ++ seq ++ "\000" ++ value
   where writer is a non-empty UUID (no ':' or '\000') and seq >= 1.
   S-expressions, JSON, and ItemPersist records never begin with '\000',
   so pre-existing unstamped values — even if their body contains '\000' —
   decode with the sentinel stamp ("", 0), which no tab can produce. Such
   a record stays an ordinary base until the key is next saved with a
   stamp; any newly written value (even one starting with '\000') is
   always prefixed with a fresh header and round-trips losslessly. */
[@deriving sexp]
type stamp = (string, int);

let unstamped: stamp = ("", 0);

let stamp_equal = ((w1, s1): stamp, (w2, s2): stamp) =>
  Int.equal(s1, s2) && String.equal(w1, w2);

let encode_record = ((writer, seq): stamp, value: string): string =>
  "\000" ++ writer ++ ":" ++ Int.to_string(seq) ++ "\000" ++ value;

let decode_record = (raw: string): (stamp, string) =>
  if (String.is_prefix(raw, ~prefix="\000")) {
    let rest = String.drop_prefix(raw, 1);
    switch (String.lsplit2(rest, ~on='\000')) {
    | None => (unstamped, raw)
    | Some((header, value)) =>
      switch (String.rsplit2(header, ~on=':')) {
      | None => (unstamped, raw)
      | Some((writer, seq_str)) =>
        switch (Int.of_string_opt(seq_str)) {
        | Some(seq) when seq > 0 && !String.is_empty(writer) => (
            (writer, seq),
            value,
          )
        | Some(_)
        | None => (unstamped, raw)
        }
      }
    };
  } else {
    (unstamped, raw);
  };

/* The one rule by which a page decides, on open or save, whether the store
   holds something newer than a write from (writer, seq) built on base. */
type store_freshness =
  | Matches_base
  | Own_earlier
  | Own_newer
  | Other_newer;

let classify_store =
    (~writer, ~seq, ~base, ~allow_absent, found: option(stamp))
    : store_freshness =>
  switch (found) {
  | Some((w, s)) when String.equal(w, writer) && s >= seq => Own_newer
  | None
  | Some(_) =>
    if (Option.equal(stamp_equal, found, base)) {
      Matches_base;
    } else {
      switch (found) {
      | None => allow_absent ? Own_earlier : Other_newer
      | Some((w, _)) => String.equal(w, writer) ? Own_earlier : Other_newer
      };
    }
  };

type reconcile =
  (~writing: string => bool, option(string), option(string)) => string;
type change = {
  value: option(string),
  dependencies: option(unit => list(string)),
  guard: option(string),
  reconcile: option((option(string), reconcile)),
  was_deleted: bool,
};
type batch = KV.t(change);
type stamped_batch = {
  seq: int,
  changes: batch,
};

/* The page sees writes immediately in cache. Only a successful transaction
   advances committed, recording each key's last observed (stamp, value). */
type tab = {
  id: string,
  mutable seq: int,
  mutable cache: KV.t(string),
  mutable committed: KV.t((stamp, string)),
  mutable staged: option(batch),
  mutable writing: option(stamped_batch),
  mutable queue: list(stamped_batch),
  journaling: bool,
  mutable entries: list((string, batch)),
  /* Concrete keys from this tab's earlier journal entries that another tab
     took (no longer in localStorage), grouped by independent batch.
     The bool records whether any taken journal deleted that key. */
  mutable taken: list(KV.t(bool)),
  mutable suspended: bool,
  mutable warned: bool,
};

let new_tab = () => {
  id: Util.Id.to_string(Util.Id.mk()),
  seq: 0,
  cache: KV.empty,
  committed: KV.empty,
  staged: None,
  writing: None,
  queue: [],
  journaling: false,
  entries: [],
  taken: [],
  suspended: false,
  warned: false,
};

let tab = ref(new_tab());
let next_seq = t => {
  t.seq = t.seq + 1;
  t.seq;
};
let kv_get = key => KV.find(tab^.cache, key);
let kv_committed = key => Option.map(KV.find(tab^.committed, key), ~f=snd);
let committed_stamp = (t, key) =>
  Option.map(KV.find(t.committed, key), ~f=fst);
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
   does not publish c if the save of c failed. Preserve was_deleted so an
   in-flight removal followed by a restore still knows this tab deleted it. */
let overlay = (~key as _, old, next) => {
  let was_deleted =
    old.was_deleted
    || next.was_deleted
    || Option.is_none(old.value)
    || Option.is_none(next.value);
  let dependencies =
    Option.is_some(next.dependencies) ? next.dependencies : old.dependencies;
  let guard = Option.is_some(next.guard) ? next.guard : old.guard;
  switch (old.reconcile, next.reconcile) {
  | (Some((before, _)), Some((base, f)))
      when Option.is_none(before) || same(old.value, base) => {
      ...next,
      dependencies,
      guard,
      reconcile: Some((before, f)),
      was_deleted,
    }
  | (None, None | Some(_))
  | (Some(_), None | Some(_)) => {
      ...next,
      dependencies,
      guard,
      was_deleted,
    }
  };
};
let is_writing = (writing, b) =>
  Option.exists(writing, ~f=w => phys_equal(w, b));
let enqueue = (~writing=None, ~seq, queue, changes) =>
  if (!KV.exists(changes, ~f=writes)) {
    queue;
  } else {
    let (same, other) =
      List.partition_tf(queue, ~f=old =>
        !is_writing(writing, old) && related(changes, old.changes)
      );
    let combined =
      List.fold_right(same, ~init=changes, ~f=(old, next) =>
        KV.add_all(old.changes, next, ~combine=overlay)
      );
    other
    @ [
      {
        seq,
        changes: combined,
      },
    ];
  };

/* Unload journal. Chrome may drop IndexedDB writes as the page closes.
   A build has its own prefix, and each tab replaces only its own entries
   when hidden again. Reading localStorage can itself throw. */
let journal_prefix = "hazel-unsaved:" ++ db_name ++ " ";
let local_storage = () =>
  try(Js.Optdef.to_option(Js_of_ocaml.Dom_html.window##.localStorage)) {
  | _ => None
  };

/* Entries removed from localStorage were taken by an opening tab. Track
   their concrete keys (never via guard) so an undo back to the pre-hide
   state bypasses save gates and emits a fresh write with allow_absent.
   Merge overlapping groups so repeated hides never duplicate keys. */
let merge_taken = (groups, next) => {
  let overlaps = (a, b) =>
    KV.existsi(a, ~f=(~key, ~data as _) => KV.mem(b, key));
  let (same, other) = List.partition_tf(groups, ~f=overlaps(next));
  let merged =
    List.fold(same, ~init=next, ~f=(acc, g) =>
      KV.add_all(acc, g, ~combine=(~key as _, a, b) => a || b)
    );
  other @ [merged];
};

let clear_taken = (t, written) =>
  t.taken =
    List.filter_map(
      t.taken,
      ~f=ks => {
        let rest =
          KV.filteri(ks, ~f=(~key, ~data as _) => !KV.mem(written, key));
        let touched = KV.length(rest) < KV.length(ks);
        let has_local =
          KV.existsi(rest, ~f=(~key, ~data as _) =>
            KV.mem(t.cache, key) || KV.mem(t.committed, key)
          );
        KV.is_empty(rest) || touched && !has_local ? None : Some(rest);
      },
    );

let journal_unclaimed = Js.string("0");
let journal_claimed = Js.string("1");

let is_unclaimed_entry = (ls, k) =>
  switch (Js.Opt.to_option(ls##getItem(Js.string(k)))) {
  | None => false
  | Some(v) =>
    v##.length == 0 || String.equal(Js.to_string(v##slice(0, 1)), "0")
  };

let sync_taken = t =>
  if (!List.is_empty(t.entries)) {
    Option.iter(
      local_storage(),
      ~f=ls => {
        let (kept, gone) =
          List.partition_tf(t.entries, ~f=((k, _)) =>
            is_unclaimed_entry(ls, k)
          );
        t.entries = kept;
        List.iter(
          List.rev(gone),
          ~f=((_, b)) => {
            let (pruned, ks) =
              KV.fold(
                b,
                ~init=(KV.empty, KV.empty),
                ~f=(~key, ~data, (pruned, ks)) =>
                if (Option.is_some(data.reconcile)) {
                  (pruned, ks);
                } else if (Option.is_none(data.value)
                           && !KV.mem(t.cache, key)
                           && !KV.mem(t.committed, key)) {
                  (KV.set(pruned, ~key, ~data=()), ks);
                } else {
                  (
                    pruned,
                    KV.set(
                      ks,
                      ~key,
                      ~data=Option.is_none(data.value) || data.was_deleted,
                    ),
                  );
                }
              );
            if (!KV.is_empty(pruned)) {
              clear_taken(t, pruned);
            };
            if (!KV.is_empty(ks)) {
              t.taken = merge_taken(t.taken, ks);
            };
          },
        );
      },
    );
  };

let drop_entries = t => {
  sync_taken(t);
  if (!List.is_empty(t.entries)) {
    Option.iter(local_storage(), ~f=ls =>
      List.iter(t.entries, ~f=((k, _)) => ls##removeItem(Js.string(k)))
    );
    t.entries = [];
  };
};

let is_taken = (t, key) => List.exists(t.taken, ~f=ks => KV.mem(ks, key));

let was_taken_deleted = (t, key) =>
  List.exists(t.taken, ~f=ks =>
    Option.value(KV.find(ks, key), ~default=false)
  );

let kv_journaled = key => {
  let t = tab^;
  sync_taken(t);
  is_taken(t, key);
};

/* Live save transaction: read the store's current stamps for this batch's
   keys, classify each with classify_store, skip the batch if our own newer
   write already landed, and otherwise write with (t.id, batch.seq) while
   restoring dependencies/guard when the store moved from base. */
let queue_requests =
    (
      t,
      st: IDBStore.store,
      view: KV.t(string),
      batch: stamped_batch,
      written: ref(KV.t((stamp, option(string)))),
      superseded: ref(bool),
    ) => {
  let safely = f =>
    try(f()) {
    | _ =>
      st##.transaction##abort;
      warn(t);
    };
  let stamp = (t.id, batch.seq);
  let put = (~at=stamp, key, v) => {
    IDBStore.put(~key, st, encode_record(at, v));
    written := KV.set(written^, ~key, ~data=(at, Some(v)));
  };
  let del = key => {
    IDBStore.delete(st, IDBStore.K(key));
    written := KV.set(written^, ~key, ~data=(stamp, None));
  };
  let get = (key, f) =>
    IDBStore.get(
      st,
      raw => safely(() => f(Option.map(raw, ~f=decode_record))),
      IDBStore.K(key),
    );
  let changes = batch.changes;
  let keys = KV.keys(changes);
  let found = Hashtbl.create(~size=List.length(keys), (module String));
  let apply_all = () => {
    let has_concrete =
      KV.exists(changes, ~f=data => Option.is_none(data.reconcile));
    let freshness_of = (key, data) => {
      let found_stamp =
        Option.bind(Hashtbl.find(found, key), ~f=Option.map(~f=fst));
      let allow_absent =
        Option.is_none(data.value)
        || data.was_deleted
        || was_taken_deleted(t, key);
      classify_store(
        ~writer=t.id,
        ~seq=batch.seq,
        ~base=committed_stamp(t, key),
        ~allow_absent,
        found_stamp,
      );
    };
    let is_superseded =
      KV.existsi(changes, ~f=(~key, ~data) =>
        if (has_concrete && Option.is_some(data.reconcile)) {
          false;
        } else {
          switch (freshness_of(key, data)) {
          | Own_newer => true
          | Matches_base
          | Own_earlier
          | Other_newer => false
          };
        }
      );
    if (is_superseded) {
      superseded := true;
    } else {
      KV.iteri(
        changes,
        ~f=(~key, ~data) => {
          let found_rec = Option.join(Hashtbl.find(found, key));
          Option.iter(data.dependencies, ~f=deps =>
            switch (freshness_of(key, data)) {
            | Matches_base => ()
            | Own_earlier
            | Own_newer
            | Other_newer =>
              List.iter(deps(), ~f=k =>
                if (!KV.mem(changes, k)) {
                  put(k, KV.find_exn(view, k));
                }
              );
              /* A deletion may also have removed the conversation. */
              if (Option.is_none(found_rec)) {
                Option.iter(data.guard, ~f=k =>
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
          switch (data.value, data.reconcile) {
          | (Some(_), Some((before, merge))) =>
            let found_val = Option.map(found_rec, ~f=snd);
            let value = merge(~writing=KV.mem(changes), before, found_val);
            if (!same(Some(value), found_val)) {
              let at =
                switch (freshness_of(key, data)) {
                | Own_newer => (t.id, next_seq(t))
                | Matches_base
                | Own_earlier
                | Other_newer => stamp
                };
              put(~at, key, value);
            } else {
              Option.iter(found_rec, ~f=((st, v)) =>
                written := KV.set(written^, ~key, ~data=(st, Some(v)))
              );
            };
          | (Some(v), None) => put(key, v)
          | (None, None | Some(_)) => del(key)
          };
        },
      );
    };
  };
  safely(() => {
    let remaining = ref(List.length(keys));
    if (remaining^ == 0) {
      apply_all();
    } else {
      List.iter(keys, ~f=k =>
        get(
          k,
          rec_opt => {
            Hashtbl.set(found, ~key=k, ~data=rec_opt);
            decr(remaining);
            if (remaining^ == 0) {
              apply_all();
            };
          },
        )
      );
    };
  });
};

/* One ordered queue. Try each batch once per pass, leaving refused
   batches in place for the next save. A subsequent save can replace
   a waiting batch but never the one already in flight. */
let rec flush = (t, pending) =>
  switch (pending) {
  | [batch, ..._] when Option.is_none(t.writing) =>
    /* A later save may remove pieces from the cache before open returns. */
    let view = t.cache;
    let written = ref(KV.empty);
    let superseded = ref(false);
    t.writing = Some(batch);
    let current = () => is_writing(t.writing, batch);
    let finish = ok =>
      if (current()) {
        t.writing = None;
        let (earlier, rest) =
          List.split_while(t.queue, ~f=b => !phys_equal(b, batch));
        let later = List.tl_exn(rest);
        /* A later edit of the same keys may reuse writes that just failed. */
        let retry =
          !ok && List.exists(later, ~f=b => related(batch.changes, b.changes));
        let ready =
          retry
            ? List.fold(later, ~init=[batch], ~f=(q, b) =>
                enqueue(~seq=b.seq, q, b.changes)
              )
            : later;
        t.queue = earlier @ (ok || retry ? ready : [batch, ...ready]);
        if (ok && ! superseded^) {
          t.committed =
            KV.fold(
              written^, ~init=t.committed, ~f=(~key, ~data as (st, v), acc) =>
              KV.change(acc, key, ~f=_ => Option.map(v, ~f=v => (st, v)))
            );
          clear_taken(t, written^);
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
        queue_requests(t, st, view, batch, written, superseded);
      }
    );
  | []
  | [_, ..._] => ()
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
        if (!t.journaling) {
          /* An editor update can still call save_left after pagehide.
             Only a save on the visible page supersedes the journal. */
          if (!List.is_empty(t.entries)
              && !KV.is_empty(changes)
              && !Util.JsUtil.page_hidden()) {
            drop_entries(t);
          };
          t.queue =
            enqueue(~writing=t.writing, ~seq=next_seq(t), t.queue, changes);
          flush(t, t.queue);
        } else {
          t.queue = enqueue(~writing=None, ~seq=0, t.queue, changes);
        };
      };
    };
  };
};

let change = (~dependencies=?, ~guard=?, ~reconcile=?, key, value) => {
  let t = tab^;
  if (!t.journaling) {
    sync_taken(t);
  };
  let before = KV.find(t.cache, key);
  if (!same(before, value) || Option.is_some(reconcile) || is_taken(t, key)) {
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
              was_deleted:
                Option.is_none(value) || was_taken_deleted(t, key),
            },
          ),
        );
    });
  } else {
    if (!t.journaling
        && !List.is_empty(t.entries)
        && !Util.JsUtil.page_hidden()
        && List.exists(t.entries, ~f=((_, b)) => KV.mem(b, key))) {
      drop_entries(t);
    };
    if (Option.is_none(t.writing) && !List.is_empty(t.queue)) {
      kv_batch(() => ());
    };
  };
};

let kv_remove = key => change(key, None);
let kv_save = (~dependencies=?, ~guard=?, ~reconcile=?, key, value) =>
  change(~dependencies?, ~guard?, ~reconcile?, key, Some(value));

/* A journal patch carries this page's (writer, seq) stamp and each concrete
   key's expected base stamp so startup applies the exact same freshness rule
   as a live save. Reconciled lists carry their local before and after. */
[@deriving sexp]
type patch_entry = {
  key: string,
  value: option(string),
  base: option(stamp),
  allow_absent: bool,
};

[@deriving sexp]
type patch = {
  writer: string,
  seq: int,
  entries: list(patch_entry),
  lists: list((string, option(string), string)),
};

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

let encode_patch = (t, seq, changes: batch) => {
  let (entries, lists) =
    KV.to_alist(changes)
    |> List.partition_map(~f=((key, data: change)) =>
         switch (data.value, data.reconcile) {
         | (Some(v), Some((before, _))) => Second((key, before, v))
         | (Some(_), None)
         | (None, None | Some(_)) =>
           First({
             key,
             value: data.value,
             base: committed_stamp(t, key),
             allow_absent:
               Option.is_none(data.value)
               || data.was_deleted
               || was_taken_deleted(t, key),
           })
         }
       );
  Sexplib.Sexp.to_string(
    sexp_of_patch({
      writer: t.id,
      seq,
      entries,
      lists,
    }),
  )
  |> Js.string;
};

let kv_journal = save => {
  let t = tab^;
  sync_taken(t);
  /* The final save sees the page's cache, but its changes and the
     editor's gates must not advance if the tab becomes visible again. */
  let queue =
    List.fold(t.queue, ~init=[], ~f=(q, b) => enqueue(~seq=0, q, b.changes));
  let snapshot = {
    ...t,
    queue,
    writing: None,
    journaling: true,
  };
  Ref.set_temporarily(tab, snapshot, ~f=save);
  /* Write every key of a previously taken journal entry at this page's
     current state, so a hide after recovery carries both edits and undos. */
  List.iter(
    snapshot.taken,
    ~f=keys => {
      let again =
        KV.mapi(keys, ~f=(~key, ~data as was_deleted) =>
          {
            value: KV.find(snapshot.cache, key),
            dependencies: None,
            guard: None,
            reconcile: None,
            was_deleted,
          }
        );
      snapshot.queue = enqueue(~seq=0, snapshot.queue, again);
    },
  );
  drop_entries(t);
  Option.iter(
    local_storage(),
    ~f=ls => {
      /* localStorage does not guarantee enumeration order. */
      let group = journal_prefix ++ Util.Id.to_string(Util.Id.mk());
      List.iteri(
        snapshot.queue,
        ~f=(i, batch) => {
          let seq = next_seq(t);
          let key = group ++ Printf.sprintf(" %08d", i);
          let put = s => ls##setItem(Js.string(key), s);
          let s = encode_patch(t, seq, batch.changes);
          try(
            {
              try(put(journal_unclaimed##concat(s))) {
              | _ =>
                try(
                  put(
                    journal_unclaimed##concat(journal_string(~pack=true, s)),
                  )
                ) {
                /* A marker survives even if the browser suppresses alerts. */
                | _ => put(Js.string(""))
                }
              };
              t.entries = [(key, batch.changes), ...t.entries];
            }
          ) {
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
  t.taken = [];
  t.writing = None;
  t.queue = [];
  t.cache = KV.empty;
  t.committed = KV.empty;
  clear_table(~failed?, kv_store, callback);
};
let kv_clear = (~callback=() => (), ()) => clear_kv(callback);

let restore_patch = (replay_list, view: KV.t((stamp, string)), text) => {
  let body =
    if (text##.length > 0) {
      let tag = Js.to_string(text##slice(0, 1));
      if (String.equal(tag, "0") || String.equal(tag, "1")) {
        text##slice_end(1);
      } else {
        failwith("invalid journal prefix");
      };
    } else {
      failwith("empty journal marker");
    };
  let { writer, seq, entries, lists } =
    journal_string(~pack=false, body)
    |> Js.to_string
    |> Sexplib.Sexp.of_string
    |> patch_of_sexp;
  let concrete_stale =
    List.exists(
      entries,
      ~f=({ key, value, base, allow_absent }) => {
        let found = Option.map(KV.find(view, key), ~f=fst);
        switch (
          classify_store(
            ~writer,
            ~seq,
            ~base,
            ~allow_absent=allow_absent || Option.is_none(value),
            found,
          )
        ) {
        | Matches_base
        | Own_earlier => false
        | Own_newer
        | Other_newer => true
        };
      },
    );
  let list_only_stale =
    List.is_empty(entries)
    && !List.is_empty(lists)
    && List.for_all(lists, ~f=((key, _, _)) =>
         switch (
           classify_store(
             ~writer,
             ~seq,
             ~base=None,
             ~allow_absent=true,
             Option.map(KV.find(view, key), ~f=fst),
           )
         ) {
         | Own_newer => true
         | Matches_base
         | Own_earlier
         | Other_newer => false
         }
       );
  if (concrete_stale || list_only_stale) {
    None;
  } else {
    let stamp = (writer, seq);
    let writes =
      List.fold(entries, ~init=KV.empty, ~f=(acc, { key, value, _ }) =>
        KV.set(acc, ~key, ~data=Option.map(value, ~f=v => (stamp, v)))
      );
    let get = key => Option.map(KV.find(view, key), ~f=snd);
    let merge = (out, (key, before, value)) => {
      let merged =
        replay_list(~get, ~writing=KV.mem(writes), key, before, value);
      if (same(get(key), Some(merged))) {
        out;
      } else {
        let found = Option.map(KV.find(view, key), ~f=fst);
        let at =
          switch (
            classify_store(
              ~writer,
              ~seq,
              ~base=None,
              ~allow_absent=true,
              found,
            )
          ) {
          | Own_newer => Option.value(found, ~default=stamp)
          | Matches_base
          | Own_earlier
          | Other_newer => stamp
          };
        KV.set(out, ~key, ~data=Some((at, merged)));
      };
    };
    let changes = List.fold(lists, ~init=writes, ~f=merge);
    Some(changes);
  };
};

let apply_stamped = (view, changes) =>
  KV.fold(changes, ~init=view, ~f=(~key, ~data, view) =>
    KV.change(view, key, ~f=_ => data)
  );

/* Replay each independent patch in the transaction which checked
   its stamps. Leave refused patches for a later startup. */
let kv_load_all = (~unreferenced, ~replay_list, callback) => {
  let t = tab^;
  let ready = (view: KV.t((stamp, string))) => {
    let values = KV.map(view, ~f=snd);
    t.cache = values;
    t.committed = view;
    callback(KV.to_alist(values));
  };
  let journal =
    Option.value_map(local_storage(), ~default=[], ~f=ls =>
      List.map(journal_items(ls), ~f=k => (ls, Js.string(k)))
    );
  with_db(db => {
    let rec load = journal => {
      let st = kv_store(db);
      let sweep = (view: KV.t((stamp, string)), keys) =>
        List.fold(
          unreferenced(
            ~get=k => Option.map(KV.find(view, k), ~f=snd),
            keys,
          ),
          ~init=view,
          ~f=(view, key) => {
            IDBStore.delete(st, IDBStore.K(key));
            KV.remove(view, key);
          },
        );
      let recover = (keys, raw_values) => {
        let view =
          List.fold2_exn(keys, raw_values, ~init=KV.empty, ~f=(acc, k, raw) =>
            KV.set(acc, ~key=k, ~data=decode_record(raw))
          );
        let rec next =
          fun
          | [] => ready(sweep(view, KV.keys(view)))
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
                /* Claim the entry synchronously before queueing IDB writes so
                   the writing tab sees it as taken even while replay is in
                   flight (same length, so quota cannot fail). */
                if (text##.length > 0
                    && String.equal(Js.to_string(text##slice(0, 1)), "0")) {
                  try(
                    ls##setItem(
                      key,
                      journal_claimed##concat(text##slice_end(1)),
                    )
                  ) {
                  | _ => ()
                  };
                };
                let updated = apply_stamped(view, changes);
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
                try(
                  KV.iteri(changes, ~f=(~key, ~data) =>
                    switch (data) {
                    | Some((at, v)) =>
                      IDBStore.put(~key, st, encode_record(at, v))
                    | None => IDBStore.delete(st, IDBStore.K(key))
                    }
                  )
                ) {
                | _ =>
                  st##.transaction##abort;
                  warn(t);
                };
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
  let (cache, committed, queue, taken) = (
    t.cache,
    t.committed,
    t.queue,
    t.taken,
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
    t.taken = taken;
    finish(false);
  };
  clear_kv(~failed, () => finish(true));
  clear_table(~failed=() => finish(false), log_store, () => finish(true));
};
