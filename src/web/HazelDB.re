/* Single shared IndexedDB database for Hazel ("log" and "kv").
   KV reads come from an in-memory cache; written records carry a leading-NUL
   version stamp (writer, seq), while unstamped dev records decode as ("", 0).
   Uncommitted transactions are keyed by unit id so newer saves merge onto
   uncommitted ones, independent units never block each other, and page-leave
   writes them synchronously to localStorage for startup recovery. */

open Ezjs_idb;
module IDBStore = Ezjs_idb.Store(StringTr, StringTr);
module KV = Util.Maps.StringMap;
module Js = Js_of_ocaml.Js;

let db_name_for_branch =
  fun
  | "dev"
  | "unknown"
  | "HEAD" => "hazel"
  | branch => "hazel:" ++ branch;
let db_name = db_name_for_branch(BuildInfo.branch);
let store_of = (name, db) => IDBStore.store(~mode=READWRITE, db, name);

let with_db = (~failed=() => (), f) => {
  let done_ = ref(false);
  let err = _ =>
    if (! done_^) {
      done_ := true;
      failed();
      print_endline("ERROR: HazelDB.open");
    };
  let upgrade = (db, e: db_upgrade) =>
    if (e.new_version >= 1 && e.old_version == 0) {
      ignore(IDBStore.create(db, "log"));
      ignore(IDBStore.create(db, "kv"));
    };
  try(openDB(~upgrade, ~error=err, ~version=1, db_name, f)) {
  | _ => err()
  };
};

/* === Stamps === */
[@deriving sexp]
type stamp = (string, int);
let unstamped: stamp = ("", 0);
let stamp_equal = ((w1, s1): stamp, (w2, s2): stamp) =>
  Int.equal(s1, s2) && String.equal(w1, w2);
let stamp_of = Option.map(~f=fst);
let encode_rec = ((w, s): stamp, v) =>
  "\000" ++ w ++ ":" ++ Int.to_string(s) ++ "\000" ++ v;
let decode_rec = raw => {
  open Option.Let_syntax;
  let ok = {
    let%bind rest = String.chop_prefix(raw, ~prefix="\000");
    let%bind (h, v) = String.lsplit2(rest, ~on='\000');
    let%bind (w, s) = String.rsplit2(h, ~on=':');
    let%bind n = Int.of_string_opt(s);
    n > 0 && !String.is_empty(w) ? Some(((w, n), v)) : None;
  };
  Option.value(ok, ~default=(unstamped, raw));
};
let own = (cmp, ~writer, ~seq) =>
  fun
  | Some((w, s)) => String.equal(w, writer) && cmp(s, seq)
  | None => false;
let is_own_newer = own((>=));
let is_own_earlier = own((<));

/* === Tab state === */
type write_op = (string, stamp, option(string));
type tx_ctx = {
  writer: string,
  seq: int,
  next_seq: unit => int,
  base: string => option((stamp, string)),
  before: string => option(string),
  found: string => option((stamp, string)),
  view: string => option(string),
  ops: list((string, option(string))),
};
type tx = {
  id: string,
  seq: int,
  view: KV.t(string),
  read: list(string),
  ops: KV.t(option(string)),
  plain: bool,
  apply: tx_ctx => list(write_op),
  journal: tx_ctx => list(string),
};
type tab = {
  writer: string,
  mutable counter: int,
  mutable cache: KV.t(string),
  mutable committed: KV.t((stamp, string)),
  /* For each key, the newest transaction of this tab that the store took, and
     the value the key had in this tab then. Another tab's changes that were
     merged into the record are only in [committed]. */
  mutable taken: KV.t((int, option(string))),
  mutable staged: option(KV.t(option(string))),
  mutable inflight: option(tx),
  mutable unsaved: KV.t(tx),
  journaling: bool,
  mutable entries: list(string),
  mutable journaled: KV.t(int),
  suspended: bool,
  mutable warned: bool,
};
let new_tab = () => {
  writer: Util.Id.to_string(Util.Id.mk()),
  counter: 0,
  cache: KV.empty,
  committed: KV.empty,
  taken: KV.empty,
  staged: None,
  inflight: None,
  unsaved: KV.empty,
  journaling: false,
  entries: [],
  journaled: KV.empty,
  suspended: false,
  warned: false,
};
let tab = ref(new_tab());
let next_seq = t => {
  t.counter = t.counter + 1;
  t.counter;
};
let kv_get = k => KV.find(tab^.cache, k);
let kv_committed = k => Option.map(KV.find(tab^.committed, k), ~f=snd);
let kv_dirty = k => KV.mem(tab^.journaled, k);
let kv_keys = () => KV.keys(tab^.cache);
let journaling = () => tab^.journaling;
let journal_prefix = "hazel-unsaved:" ++ db_name ++ " ";
let local_storage = () =>
  try(Js.Optdef.to_option(Js_of_ocaml.Dom_html.window##.localStorage)) {
  | _ => None
  };
let rm_all = keys =>
  Option.iter(local_storage(), ~f=ls =>
    List.iter(keys(ls), ~f=k => ls##removeItem(Js.string(k)))
  );
let warn = (~reopening=false, t) =>
  if (!t.warned) {
    t.warned = true;
    Util.JsUtil.alert(
      reopening
        ? "Hazel could not save all changes before the page closed. Check your recent edits and the available storage in this browser."
        : "Hazel could not save your latest changes in this browser. Export your work before closing the page and check the available storage.",
    );
  };
let safe_tx = (t, st: IDBStore.store, f) =>
  try(f()) {
  | _ =>
    st##.transaction##abort;
    warn(t);
  };
let on_settle = (~saving=?, st: IDBStore.store, done_) => {
  let tx = st##.transaction;
  let cb = f => Ezjs_min.AOpt.def(Js.wrap_callback(_ => f()));
  tx##.oncomplete := cb(() => done_(true));
  tx##.onabort :=
    cb(() => {
      done_(false);
      if (Ezjs_min.AOpt.test(tx##.error)) {
        Option.iter(saving, ~f=warn);
      };
    });
};
let write_ops = (st: IDBStore.store, ops) =>
  List.iter(ops, ~f=((key, at, v)) =>
    switch (v) {
    | Some(v) => IDBStore.put(~key, st, encode_rec(at, v))
    | None => IDBStore.delete(st, IDBStore.K(key))
    }
  );
let apply_ops = (ops, base) =>
  List.fold(ops, ~init=base, ~f=(a, (k, s, v)) =>
    KV.change(a, k, ~f=_ => Option.map(v, ~f=v => (s, v)))
  );
let ordered = t =>
  List.sort(KV.data(t.unsaved), ~compare=(a, b) =>
    Int.compare(a.seq, b.seq)
  );
let merge_ops = (a, b) => KV.add_all(a, b, ~combine=(~key as _, _, v) => v);
/* A newer transaction can be taken before an older one is tried again. */
let take = (b: tx, taken) =>
  List.fold(b.read, ~init=taken, ~f=(a, k) =>
    KV.change(
      a,
      k,
      ~f=
        fun
        | Some((seq, _)) as newer when seq > b.seq => newer
        | Some(_)
        | None => Some((b.seq, KV.find(b.view, k))),
    )
  );
let mk_ctx = (~taken, t, b: tx, seq, found) => {
  writer: t.writer,
  seq,
  next_seq: () => next_seq(t),
  base: KV.find(t.committed),
  before: k => Option.bind(KV.find(taken, k), ~f=snd),
  found,
  view: k =>
    switch (KV.find(taken, k)) {
    | Some((seq, v)) when seq > b.seq => v
    | Some(_)
    | None => KV.find(b.view, k)
    },
  ops: KV.to_alist(b.ops),
};

/* === Live transactions === */
let run_tx = (t, st, b: tx, written) => {
  let rec fetch = acc =>
    fun
    | [] => {
        let ws = b.apply(mk_ctx(~taken=t.taken, t, b, b.seq, KV.find(acc)));
        write_ops(st, ws);
        written := ws;
      }
    | [k, ...ks] => {
        let put = (a, r) => KV.set(a, ~key=k, ~data=decode_rec(r));
        let got = raw =>
          safe_tx(t, st, () =>
            fetch(Option.fold(raw, ~init=acc, ~f=put), ks)
          );
        IDBStore.get(st, got, IDBStore.K(k));
      };
  safe_tx(t, st, () => fetch(KV.empty, b.read));
};

let rec flush = (t, todo) =>
  switch (t.inflight, todo) {
  | (None, [b, ..._]) =>
    let written = ref([]);
    t.inflight = Some(b);
    let live = () => Option.exists(t.inflight, ~f=phys_equal(b));
    let done_ = ok =>
      if (live()) {
        t.inflight = None;
        if (ok) {
          let keep = Option.filter(~f=c => c.seq != b.seq);
          t.unsaved = KV.change(t.unsaved, b.id, ~f=keep);
          t.committed = apply_ops(written^, t.committed);
          t.taken = take(b, t.taken);
          let still_dirty = Option.filter(~f=j => b.seq < j);
          t.journaled =
            List.fold(b.read, ~init=t.journaled, ~f=(a, k) =>
              KV.change(a, k, ~f=still_dirty)
            );
        };
        flush(t, List.filter(ordered(t), ~f=c => c.seq > b.seq));
      };
    let failed = () => {
      done_(false);
      warn(t);
    };
    let on_db = db =>
      if (live()) {
        let st = store_of("kv", db);
        on_settle(~saving=t, st, done_);
        run_tx(t, st, b, written);
      };
    with_db(~failed, on_db);
  | (Some(_), _)
  | (None, []) => ()
  };

let drop_entries = t =>
  if (!List.is_empty(t.entries)) {
    rm_all(_ => t.entries);
    t.entries = [];
  };

let enqueue = (t, id, read, ops, plain, apply, journal) => {
  if (!t.journaling && !Util.JsUtil.page_hidden()) {
    drop_entries(t);
  };
  /* This one also stands for what is still unsaved of its own unit and of the
     units that it deletes: saved later, those would come back. */
  let stands_for = (o: tx) =>
    !plain
    && !o.plain
    && (
      String.equal(o.id, id)
      || Option.exists(KV.find(ops, o.id), ~f=Option.is_none)
    );
  let (older, rest) = KV.partition_tf(t.unsaved, ~f=stands_for);
  t.unsaved = rest;
  let older =
    List.sort(KV.data(older), ~compare=(a, b) => Int.compare(a.seq, b.seq));
  let ops =
    merge_ops(
      List.fold(older, ~init=KV.empty, ~f=(a, o) => merge_ops(a, o.ops)),
      ops,
    );
  let read =
    List.dedup_and_sort(
      List.concat_map(older, ~f=o => o.read) @ read,
      ~compare=String.compare,
    );
  let data = {
    id,
    seq: next_seq(t),
    view: t.cache,
    read,
    ops,
    plain,
    apply,
    journal,
  };
  t.unsaved = KV.set(t.unsaved, ~key=id, ~data);
  if (!t.journaling) {
    flush(t, ordered(t));
  };
};

let kv_tx = (~id, ~read, ~ops, ~cache=[], ~apply, ~journal, ()) => {
  let t = tab^;
  if (!t.suspended) {
    let put = ((k, v)) => t.cache = KV.change(t.cache, k, ~f=_ => v);
    List.iter(ops @ cache, ~f=put);
    let fold = (m, (k, v)) => KV.set(m, ~key=k, ~data=v);
    enqueue(
      t,
      id,
      read,
      List.fold(ops, ~init=KV.empty, ~f=fold),
      false,
      apply,
      journal,
    );
  };
};

/* === Plain KV batches === */
[@deriving sexp]
type plain_patch = (stamp, list((string, option(string), option(stamp))));
let plain_tag = "P:";
let apply_plain = (c: tx_ctx) =>
  List.filter_map(c.ops, ~f=((k, v)) =>
    is_own_newer(~writer=c.writer, ~seq=c.seq, stamp_of(c.found(k)))
      ? None : Some((k, (c.writer, c.seq), v))
  );
let journal_plain = (c: tx_ctx) => {
  let row = ((k, v)) => (k, v, stamp_of(c.base(k)));
  let p = ((c.writer, c.seq), List.map(c.ops, ~f=row));
  [plain_tag ++ Sexplib.Sexp.to_string(sexp_of_plain_patch(p))];
};
let submit_plain = (t, ops) => {
  let has = o =>
    o.plain && KV.existsi(o.ops, ~f=(~key, ~data as _) => KV.mem(ops, key));
  let (hit, rest) = KV.partition_tf(t.unsaved, ~f=has);
  let ops =
    KV.fold(hit, ~init=ops, ~f=(~key as _, ~data as o, a) =>
      merge_ops(o.ops, a)
    );
  let read = KV.keys(ops);
  let id = Option.value(List.hd(read), ~default="");
  t.unsaved = rest;
  enqueue(t, id, read, ops, true, apply_plain, journal_plain);
};
let kv_batch = f => {
  let t = tab^;
  switch (t.suspended, t.staged) {
  | (true, _) => ()
  | (false, Some(_)) => f()
  | (false, None) =>
    let before = t.cache;
    t.staged = Some(KV.empty);
    let ops =
      try(
        {
          f();
          Option.value_exn(t.staged);
        }
      ) {
      | exn =>
        t.cache = before;
        t.staged = None;
        raise(exn);
      };
    t.staged = None;
    if (!KV.is_empty(ops)) {
      submit_plain(t, ops);
    } else if (!t.journaling) {
      flush(t, ordered(t));
    };
  };
};
let change_plain = (key, value) =>
  kv_batch(() => {
    let t = tab^;
    let same = Option.equal(String.equal, KV.find(t.cache, key), value);
    if (!same || KV.mem(t.journaled, key)) {
      t.cache = KV.change(t.cache, key, ~f=_ => value);
      t.staged =
        Some(KV.set(Option.value_exn(t.staged), ~key, ~data=value));
    };
  });
let kv_remove = key => change_plain(key, None);
let kv_save = (key, value) => change_plain(key, Some(value));

let replay_plain = (find, raw) => {
  let ((writer, seq) as at, es) =
    raw |> Sexplib.Sexp.of_string |> plain_patch_of_sexp;
  let st = k => stamp_of(find(k));
  let own_old =
    List.exists(es, ~f=((k, _, _)) =>
      is_own_earlier(~writer, ~seq, st(k))
    );
  let ok = ((k, v, base)) => {
    let f = st(k);
    Option.equal(stamp_equal, f, base)
    || is_own_newer(~writer, ~seq, f)
    || is_own_earlier(~writer, ~seq, f)
    || Option.is_none(f)
    && (Option.is_none(v) || own_old);
  };
  let emit = ((k, v, _)) =>
    is_own_newer(~writer, ~seq, st(k)) ? None : Some((k, at, v));
  List.for_all(es, ~f=ok) ? List.filter_map(es, ~f=emit) : [];
};

/* === Unload journal and startup recovery === */
let journal_string = (~pack, s: Js.t(Js.js_string)): Js.t(Js.js_string) =>
  Js.Unsafe.fun_call(
    Js.Unsafe.pure_js_expr(
      {|(function(p,s){if(p){if(/[^\x00-\x7f]/.test(s))return s;return '!'+new TextDecoder('utf-16le').decode(new TextEncoder().encode(s.length%2?s+' ':s));}if(s[0]!=='!')return s;const b=new DataView(new ArrayBuffer(2*(s.length-1)));for(let i=1;i<s.length;i++)b.setUint16(2*(i-1),s.charCodeAt(i),true);return new TextDecoder().decode(b);})|},
    ),
    [|Js.Unsafe.inject(Js.bool(pack)), Js.Unsafe.inject(s)|],
  );
let put_journal = (ls, key, cands) => {
  let k = Js.string(key);
  let set = v =>
    switch (ls##setItem(k, v)) {
    | exception _ => false
    | () => true
    };
  let one = s =>
    set(Js.string(s)) || set(journal_string(~pack=true, Js.string(s)));
  List.exists(cands, ~f=one) || set(Js.string(""));
};
let kv_journal = save => {
  let t = tab^;
  let snap = {
    ...t,
    inflight: None,
    journaling: true,
  };
  Ref.set_temporarily(tab, snap, ~f=save);
  let has = k =>
    KV.exists(snap.unsaved, ~f=b => List.mem(b.read, k, ~equal=String.equal));
  let pick = (~key, ~data as _) =>
    has(key) ? None : Some(KV.find(snap.cache, key));
  let extra = KV.filter_mapi(t.journaled, ~f=pick);
  if (!KV.is_empty(extra)) {
    submit_plain(snap, extra);
  };
  drop_entries(t);
  /* The entries are replayed in this order, each on top of those before. */
  let taken = ref(t.taken);
  let write = ls => {
    let group = journal_prefix ++ Util.Id.to_string(Util.Id.mk());
    let one = (i, b) => {
      let key = group ++ Printf.sprintf(" %08d", i);
      let jseq = next_seq(t);
      let cs = b.journal(mk_ctx(~taken=taken^, t, b, jseq, _ => None));
      taken := take(b, taken^);
      if (put_journal(ls, key, cs)) {
        t.entries = [key, ...t.entries];
        let mark =
          Option.exists(KV.find(t.unsaved, b.id), ~f=u => u.seq == b.seq)
            ? b.seq : jseq;
        t.journaled =
          List.fold(b.read, ~init=t.journaled, ~f=(a, k) =>
            KV.set(a, ~key=k, ~data=mark)
          );
      } else {
        warn(t);
      };
    };
    List.iteri(ordered(snap), ~f=one);
  };
  Option.iter(local_storage(), ~f=write);
};
let journal_items = ls =>
  List.init(ls##.length, ~f=i => Js.Opt.to_option(ls##key(i)))
  |> List.filter_map(~f=Option.map(~f=Js.to_string))
  |> List.filter(~f=String.is_prefix(~prefix=journal_prefix))
  |> List.sort(~compare=String.compare);

let rec next_replay = (t, ~replay, view) =>
  fun
  | [] => None
  | [(ls, key), ...rest] =>
    switch (Js.Opt.to_option(ls##getItem(key))) {
    | None => next_replay(t, ~replay, view, rest)
    | Some(text) =>
      if (text##.length == 0) {
        warn(~reopening=true, t);
      };
      let body = journal_string(~pack=false, text) |> Js.to_string;
      let decoded =
        try(
          switch (String.chop_prefix(body, ~prefix=plain_tag)) {
          | Some(p) => replay_plain(KV.find(view), p)
          | None => replay(KV.find(view), body)
          }
        ) {
        | _ => []
        };
      switch (decoded) {
      | [] =>
        ls##removeItem(key);
        next_replay(t, ~replay, view, rest);
      | writes => Some((ls, key, writes, rest))
      };
    };

let kv_load_all = (~unreferenced, ~replay, callback) => {
  let t = tab^;
  let sweep = (st, view) => {
    let get = k => Option.map(KV.find(view, k), ~f=snd);
    let drop = (v, k) => {
      IDBStore.delete(st, IDBStore.K(k));
      KV.remove(v, k);
    };
    List.fold(unreferenced(~get, KV.keys(view)), ~init=view, ~f=drop);
  };
  let ready = view => {
    t.cache = KV.map(view, ~f=snd);
    t.committed = view;
    t.taken = KV.map(t.cache, ~f=v => (0, Some(v)));
    callback(KV.to_alist(t.cache));
  };
  let rec load = (db, journal) => {
    let st = store_of("kv", db);
    let on_view = view =>
      switch (next_replay(t, ~replay, view, journal)) {
      | None => ready(sweep(st, view))
      | Some((ls, key, writes, rest)) =>
        let last = List.is_empty(rest);
        let upd = apply_ops(writes, view);
        let upd = last ? sweep(st, upd) : upd;
        let done_ = ok => {
          if (ok) {
            ls##removeItem(key);
          };
          last ? ready(ok ? upd : view) : load(db, rest);
        };
        on_settle(~saving=t, st, done_);
        safe_tx(t, st, () => write_ops(st, writes));
      };
    let error = _ => print_endline("ERROR: HazelDB.kv_load_all");
    let add = (a, k, r) => KV.set(a, ~key=k, ~data=decode_rec(r));
    IDBStore.get_all_keys(~error, st, ks =>
      IDBStore.get_all(~error, st, vs =>
        on_view(List.fold2_exn(ks, vs, ~init=KV.empty, ~f=add))
      )
    );
  };
  let keys = ls => List.map(journal_items(ls), ~f=k => (ls, Js.string(k)));
  let journal = Option.value_map(local_storage(), ~default=[], ~f=keys);
  with_db(db => load(db, journal));
};

/* === Log and clear operations === */
let log_add = (key, v) =>
  with_db(db =>
    IDBStore.add(~key, ~callback=_ => (), store_of("log", db), v)
  );
let log_get_all = f => {
  let error = _ => print_endline("ERROR: HazelDB.log_get_all");
  with_db(db => IDBStore.get_all(~error, store_of("log", db), f));
};
let clear_failed = () =>
  Util.JsUtil.alert(
    "Hazel could not finish resetting the data in this browser. Please try again.",
  );
let clear_store = (name, done_) => {
  let on_db = db => {
    let st = store_of(name, db);
    on_settle(st, done_);
    IDBStore.clear(st);
  };
  with_db(~failed=() => done_(false), on_db);
};
let clear_one = (name, callback) =>
  clear_store(name, ok => ok ? callback() : clear_failed());
let log_clear = (~callback=() => (), ()) => clear_one("log", callback);
let kv_clear = (~callback=() => (), ()) => {
  rm_all(journal_items);
  tab := new_tab();
  clear_one("kv", callback);
};
let clear_all = (~callback, ()) => {
  let clr = ls =>
    try(ls##clear) {
    | _ => ()
    };
  Option.iter(local_storage(), ~f=clr);
  let (saved, rem, ok) = (tab^, ref(2), ref(true));
  tab :=
    {
      ...new_tab(),
      suspended: true,
    };
  let done_ = s => {
    ok := ok^ && s;
    decr(rem);
    if (rem^ == 0) {
      ok^
        ? callback()
        : {
          tab := saved;
          clear_failed();
        };
    };
  };
  List.iter(["kv", "log"], ~f=n => clear_store(n, done_));
};
