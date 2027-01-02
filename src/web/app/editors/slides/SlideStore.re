open Haz3lcore;
open Util;
open Poly;

/* Without an editor, it is the built-in slide of its name, never opened: also
   where that is a derivation. */
[@deriving sexp]
type code_persistent = {
  editor: option(CellEditor.Model.persistent),
  agent: Agent.Persistent.t,
};

[@deriving sexp]
type kind_persistent('code) =
  | CodePersist('code)
  | DrvPersist(DerivationExerciseMode.Model.persistent);

[@deriving sexp]
type exported_slide = {
  name: string,
  kind: kind_persistent(code_persistent),
};

[@deriving sexp]
type export = (int, list(exported_slide));

/* Per-slide IndexedDB persistence. Each slide's editor and agent
   data is stored as separate HazelDB KV keys, so autosave only writes
   the current slide.

   Key layout:
     <prefix>:_meta         → selected position and (id, name) pairs
     <prefix>:<id>        → kind_persistent(program)
     item:<fresh id>        → segment and backup text
     <prefix>:<id>:agent  → Agent.Persistent.t */
[@deriving (show({ with_path: false }), sexp, yojson)]
type slide_meta = {
  current: int,
  names: list(string),
};

/* The modes that show slides. Each has a deck of its own. Users' slides are
   saved under these prefixes, so they are to stay as they are. */
type mode =
  | Scratch
  | Documentation;

let prefix = (mode: mode): string =>
  switch (mode) {
  | Scratch => "scratch"
  | Documentation => "doc"
  };

/* A display name may be chosen by two tabs. Give each addition its
   own storage key before queuing any writes. Only the label in the
   list has to change when those choices meet in the transaction. */
[@deriving sexp]
type index = {
  selected: int,
  slots: list((string, string)),
};

let meta_key = (mode: mode): string => prefix(mode) ++ ":_meta";
let program_key = (mode, id) => prefix(mode) ++ ":" ++ id;
let chat_key = (mode, id) => program_key(mode, id) ++ ":agent";

let read = (~get=HazelDB.kv_get, key, decode) =>
  Option.bind(get(key), ~f=Store.decode(decode));

/* The keys of a slide whose id is its name, as in initial, exported and
   imported decks. The editor keeps to them for every name, including
   those ending in ":agent". */
let slide_keys = (mode, name) => [
  program_key(mode, name),
  chat_key(mode, name),
];
let roster_keys = (mode, names) => [
  meta_key(mode),
  ...List.concat_map(names, ~f=slide_keys(mode)),
];

let distinct_keys = (mode, ids) =>
  !List.contains_dup(roster_keys(mode, ids), ~compare=String.compare);

/* A roster from a file or the browser's store must select a slide and
   keep every slide, conversation and the roster itself under distinct keys. */
let valid_roster = (mode, { current, names }) =>
  current >= 0 && current < List.length(names) && distinct_keys(mode, names);

let metadata = m => {
  current: m.selected,
  names: List.map(m.slots, ~f=snd),
};

/* A stored index has two sets of keys. The ids address the current
   records and the labels become keys on import into a fresh store.
   Check both once, before looking up a slide or reusing an id. */
let parse_index =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly, ~cache_size_bound=4, ((mode, raw)) =>
    Store.decode(index_of_sexp, raw)
    |> Option.filter(~f=m =>
         valid_roster(mode, metadata(m))
         && distinct_keys(mode, List.map(m.slots, ~f=fst))
       )
  );
let decode = (mode, raw) => Option.bind(raw, ~f=s => parse_index((mode, s)));
let read_index = (~get=HazelDB.kv_get, mode) =>
  decode(mode, get(meta_key(mode)));
let id_of = (slots, name) =>
  List.find_map(slots, ~f=((id, n)) =>
    String.equal(name, n) ? Some(id) : None
  );
let locate = (mode, name) =>
  Option.bind(read_index(mode), ~f=m => id_of(m.slots, name))
  |> Option.value(~default=name);
let slide_key = (mode, name) => program_key(mode, locate(mode, name));
let agent_key = (mode, name) => chat_key(mode, locate(mode, name));

/* Whether a slide newly called `name` would write over nothing of the slides
   `names`. Distinct names are not enough: "_meta" is the roster's key, and
   "A:agent" that of A's conversation. Every new name is to pass this. */
let keys_are_free = (mode: mode, ~names: list(string), name: string): bool => {
  let used = roster_keys(mode, names);
  !
    List.exists(
      slide_keys(mode, name),
      ~f=List.mem(used, ~equal=String.equal),
    );
};

let next_name = (~is_free, prefix) =>
  Sequence.unfold(~init=1, ~f=i =>
    Some((prefix ++ " " ++ string_of_int(i), i + 1))
  )
  |> Sequence.find_exn(~f=is_free);

let free_name = (mode, slots, name) => {
  let is_free = keys_are_free(mode, ~names=List.map(slots, ~f=snd));
  if (is_free(name)) {
    name;
  } else {
    let prefix =
      if (String.is_prefix(name, ~prefix="Derivation ")) {
        "Derivation";
      } else if (String.is_prefix(name, ~prefix="Scratchpad ")) {
        "Scratchpad";
      } else {
        name;
      };
    next_name(~is_free, prefix);
  };
};

let write = (key, encode, value) =>
  HazelDB.kv_save(key, value |> encode |> Sexplib.Sexp.to_string);

let load_meta = mode => Option.map(read_index(mode), ~f=metadata);
let load_agent = (mode, name) =>
  read(agent_key(mode, name), Agent.Persistent.t_of_sexp);

/* Keep the stepper's decoder outside the decoder for the program.
   The representation of the result in the record stays the same. */
type saved_result = EvalResult.Model.persistent;
let sexp_of_saved_result = EvalResult.Model.sexp_of_persistent;
let saved_result_of_sexp = raw =>
  try(EvalResult.Model.persistent_of_sexp(raw)) {
  | _ => EvalResult.Model.(persist(init))
  };

/* Exported slides keep their single zipper and conversation. In storage
   a code slide points at the items, with its conversation only under its
   own key. A built-in with no editor needs only the conversation. */
[@deriving sexp]
type program = {
  root: Sort.t,
  result: saved_result,
  items: ItemPersist.t,
};

let item_store: ItemPersist.store = {
  get: HazelDB.kv_get,
  set: (key, data) => HazelDB.kv_save(key, data),
  remove: HazelDB.kv_remove,
};

let stored = (~get=?, key) =>
  read(~get?, key, kind_persistent_of_sexp(program_of_sexp));
let item_keys = (~get=HazelDB.kv_get, ~unreadable=() => (), key) =>
  switch (stored(~get, key)) {
  | Some(CodePersist({ items, _ })) => ItemPersist.keys(items)
  | Some(DrvPersist(_)) => []
  | None =>
    if (Option.is_some(get(key))) {
      unreadable();
    };
    [];
  };

let full_slide = (key, chat, ~get) => {
  let items =
    item_keys(~get, key)
    |> List.filter_map(~f=k => Option.map(get(k), ~f=v => (k, Some(v))));
  [(key, get(key)), (chat, get(chat)), ...items];
};

let save_agent_plain = (mode, name, agent) =>
  write(agent_key(mode, name), Agent.Persistent.sexp_of_t, agent);

/* A damaged record may refer to any definition left over after the
   readable records are accounted for. Leave those alone until an edit.
   Then keep their keys beside the original record for manual recovery. */
[@deriving sexp]
type backup = (string, string, list(string));
let backup_prefix = "unreadable:";
let leftovers = (~get, keys) => {
  let uncertain = ref(false);
  let unreadable = () => uncertain := true;
  let unused =
    Hash_set.of_list(
      (module String),
      List.filter(keys, ~f=ItemPersist.is_key),
    );
  let keep = ids => List.iter(ids, ~f=Hash_set.remove(unused));
  if (!Hash_set.is_empty(unused)) {
    /* An invalid index cannot be opened, but its records may still
       be the only references to definitions. */
    List.iter([Scratch, Documentation], ~f=mode =>
      Option.iter(read(~get, meta_key(mode), index_of_sexp), ~f=meta =>
        List.iter(meta.slots, ~f=((id, _)) =>
          keep(item_keys(~get, ~unreadable, program_key(mode, id)))
        )
      )
    );
    List.iter(keys, ~f=key =>
      if (String.is_prefix(key, ~prefix=backup_prefix)) {
        switch (read(~get, key, backup_of_sexp)) {
        | Some((_, _, ids)) => keep(ids)
        | None => unreadable()
        };
      }
    );
  };
  (uncertain^, Hash_set.to_list(unused));
};
let unreferenced_items = (~get, keys) => {
  let (uncertain, items) = leftovers(~get, keys);
  uncertain ? [] : items;
};
let replace_items_delta = (delta, key) => {
  let unreadable = () => {
    let raw = Option.value_exn(HazelDB.kv_get(key));
    let (_, ids) = leftovers(~get=HazelDB.kv_get, HazelDB.kv_keys());
    let backup = (key, raw, ids) |> sexp_of_backup |> Sexplib.Sexp.to_string;
    delta :=
      [(backup_prefix ++ Id.to_string(Id.mk()), Some(backup)), ...delta^];
  };
  List.iter(item_keys(~unreadable, key), ~f=k =>
    delta := [(k, None), ...delta^]
  );
};

/* A gate is valid only for the value that installed it. In particular a
   reset, failed batch or import can change a key behind the editor's back.
   Hiding the tab advances neither the synchronous store nor its gates. */
let previous = (table, key) =>
  switch (Hashtbl.find(table, key), HazelDB.kv_get(key)) {
  | (Some((raw, state)), Some(current)) when phys_equal(raw, current) =>
    Some(state)
  | _ => None
  };

let remember = (table, key, state) =>
  if (!HazelDB.journaling()) {
    Option.iter(HazelDB.kv_get(key), ~f=raw =>
      Hashtbl.set(table, ~key, ~data=(raw, state))
    );
  };

type stamp = (Sort.t, EvalResult.Model.persistent, Zipper.t);
let stamp_equal = ((root, result, z): stamp, (root', result', z'): stamp) => {
  let { relatives, selection, caret, refractors }: Zipper.t = z;
  Sort.equal(root, root')
  && Poly.equal(result, result')
  && (
    phys_equal(z, z')
    || phys_equal(relatives, z'.relatives)
    && phys_equal(selection, z'.selection)
    && phys_equal(caret, z'.caret)
    && phys_equal(refractors, z'.refractors)
  );
};

let content = Hashtbl.create(~size=8, (module String));

let delta_item_store = (delta): ItemPersist.store => {
  get: HazelDB.kv_get,
  set: (k, v) => delta := [(k, Some(v)), ...delta^],
  remove: k => delta := [(k, None), ...delta^],
};

let stage_items = (~delta, key, ~root, ~result, z) => {
  let stamp = (root, result, z);
  let last = previous(content, key);
  let unchanged = (((_, _, old) as s, saved)) =>
    stamp_equal(s, stamp)
    /* A recovery is a preview until the program changes. Do not
       replace the remaining definitions on an autosave or a move. */
    || Option.is_none(saved)
    && Poly.equal(Zipper.zip(old), Zipper.zip(z));
  if (HazelDB.kv_dirty(key) || !Option.exists(last, ~f=unchanged)) {
    let prev = Option.bind(last, ~f=snd);
    if (Option.is_none(prev)) {
      replace_items_delta(delta, key);
    };
    let (items, saved) =
      ItemPersist.save(~store=delta_item_store(delta), ~prev, z);
    let value =
      CodePersist({
        root,
        result,
        items,
      })
      |> sexp_of_kind_persistent(sexp_of_program)
      |> Sexplib.Sexp.to_string;
    delta := [(key, Some(value)), ...delta^];
    Some((stamp, Some(saved)));
  } else {
    None;
  };
};

let load_slide_kind = (mode, name) => {
  let key = slide_key(mode, name);
  switch (stored(key)) {
  | Some(CodePersist({ root, result, items })) =>
    let (z, saved) = ItemPersist.load(~store=item_store, ~root, items);
    Some(CodePersist(((root, result, z), saved)));
  | Some(DrvPersist(p)) => Some(DrvPersist(p))
  | None => None
  };
};

/* Change-gate for agent saves: serializing a long conversation on
   every editor autosave is the expensive part, so skip when the agent
   model is physically unchanged (edits rebuild the slide record
   but reuse the agent field). */
let last_saved_agent: Hashtbl.t(string, (string, Agent.Model.t)) =
  Hashtbl.create(~size=8, (module String));
let last_agent_save_ts: Hashtbl.t(string, float) =
  Hashtbl.create(~size=8, (module String));

let encode = m => Sexplib.Sexp.to_string(sexp_of_index(m));
let has = slots => List.Assoc.mem(slots, ~equal=String.equal);
let labels = slots => List.map(slots, ~f=snd);
let same_opt = Option.equal(String.equal);

/* The one union-by-id merge for slide lists (Rule 4). Slides added by another
   tab are kept; a deleted slide comes back only if this transaction writes it,
   or if a conflicting deletion was protected. */
let merge_index =
    (~protected=_ => false, mode, requested, value, ~writing, before, found) => {
  let changed = id =>
    writing(program_key(mode, id)) || writing(chat_key(mode, id));
  /* Only the initial deck can introduce unopened built-ins. Later
     additions have their own ids and must supply their contents. */
  let supplies = ((id, name)) =>
    changed(id)
    || (Option.is_none(before) || Option.is_none(found))
    && String.equal(id, name);
  let before_idx = decode(mode, before);
  let old = Option.value_map(before_idx, ~default=[], ~f=m => m.slots);
  if (Option.equal(String.equal, before, found)
      && List.for_all(requested.slots, ~f=s =>
           has(old, fst(s)) || supplies(s)
         )) {
    value;
  } else {
    let disk =
      Option.value(
        decode(mode, found),
        ~default={
          selected: 0,
          slots: [],
        },
      );
    let active = List.nth_exn(requested.slots, requested.selected) |> fst;
    let kept =
      List.filter(disk.slots, ~f=((id, _)) =>
        has(requested.slots, id)
        || protected(program_key(mode, id))
        || !has(old, id)
        && !changed(id)
      );
    let rec add = (slots, pending) =>
      switch (pending) {
      | [] => slots
      | [(id, name), ...later] =>
        if (has(slots, id) || !supplies((id, name))) {
          add(slots, later);
        } else {
          let name = free_name(mode, slots, name);
          let (left, right) =
            List.split_while(slots, ~f=((k, _)) => !has(later, k));
          add(left @ [(id, name), ...right], later);
        }
      };
    let slots = add(kept, requested.slots);
    let position = id =>
      List.findi(slots, ~f=(_, (k, _)) => String.equal(k, id))
      |> Option.map(~f=fst);
    let before_active =
      Option.bind(before_idx, ~f=b => List.nth(b.slots, b.selected))
      |> Option.map(~f=fst);
    let disk_active =
      List.nth(disk.slots, disk.selected) |> Option.map(~f=fst);
    let want =
      Option.equal(String.equal, before_active, Some(active))
        ? Option.first_some(disk_active, Some(active)) : Some(active);
    let selected =
      Option.first_some(Option.bind(want, ~f=position), position(active))
      |> Option.value(~default=0);
    encode({
      selected,
      slots,
    });
  };
};

let parse_slide_key = (key: string): option((mode, string)) =>
  List.find_map([Scratch, Documentation], ~f=mode =>
    String.chop_prefix(key, ~prefix=prefix(mode) ++ ":")
    |> Option.filter(~f=_ => !String.equal(key, meta_key(mode)))
    |> Option.map(~f=id => (mode, id))
  );

/* Rule 3: when a close journal hits another tab's stamp on a slide, keep it
   as a slide of its own with the next free name and fresh item keys. A
   deterministic storage id lets a second tab reading the same journal entry
   recognise that it was already recovered. */
let recover_conflict = (~get, ~writer, ~seq, ~anchor, ~label, entries) => {
  open Option.Let_syntax;
  let%bind (mode, old_id) = parse_slide_key(anchor);
  let rec_id = "rec-" ++ writer ++ "-" ++ Int.to_string(seq);
  let rec_key = program_key(mode, rec_id);
  let%bind () = Option.is_some(get(rec_key)) ? None : Some();
  let map =
    List.fold(entries, ~init=Maps.StringMap.empty, ~f=(a, (k, v)) =>
      Maps.StringMap.change(a, k, ~f=_ => v)
    );
  let%bind raw = Maps.StringMap.find(map, anchor);
  let get_item = k =>
    Option.first_some(Maps.StringMap.find(map, k), get(k));
  let writes =
    switch (Store.decode(kind_persistent_of_sexp(program_of_sexp), raw)) {
    | Some(CodePersist({ root, result, items })) =>
      let puts = ref([]);
      let items =
        ItemPersist.clone(
          ~get=get_item,
          ~put=(k, v) => puts := [(k, Some(v)), ...puts^],
          items,
        );
      let prog =
        CodePersist({
          root,
          result,
          items,
        })
        |> sexp_of_kind_persistent(sexp_of_program)
        |> Sexplib.Sexp.to_string;
      [(rec_key, Some(prog)), ...puts^];
    | Some(DrvPersist(_))
    | None => [(rec_key, Some(raw))]
    };
  let writes =
    Option.value_map(
      Maps.StringMap.find(map, chat_key(mode, old_id)), ~default=writes, ~f=c =>
      [(chat_key(mode, rec_id), Some(c)), ...writes]
    );
  let disk =
    Option.value(
      read_index(~get, mode),
      ~default={
        selected: 0,
        slots: [],
      },
    );
  let name = free_name(mode, disk.slots, label);
  let idx = {
    selected: disk.selected,
    slots: disk.slots @ [(rec_id, name)],
  };
  Some([(meta_key(mode), Some(encode(idx))), ...writes]);
};

/* Close-journal payload for a slide and/or slide list (Rule 3). */
[@deriving sexp]
type journal_entry = {
  writer: string,
  seq: int,
  slide: option((string, string, option(HazelDB.stamp))),
  ops: list((string, option(string))),
  full: option(list((string, option(string)))),
  meta: option((string, option(string), string)),
};

let is_anchor_del = (ops, anchor) =>
  Option.exists(
    List.Assoc.find(ops, anchor, ~equal=String.equal),
    ~f=Option.is_none,
  );

/* Decide the IndexedDB writes for one slide and/or slide-list transaction.
   Live saves overwrite on conflict with the whole slide (Rule 2); close
   journals keep a conflicting edit as a slide of its own (Rule 3). */
let plan_tx =
    (
      ~live,
      ~writer,
      ~seq,
      ~next_seq,
      ~find,
      ~base_slide,
      ~base_meta,
      ~slide,
      ~ops,
      ~full,
      ~meta,
    )
    : list(HazelDB.write_op) => {
  let stamp = (writer, seq);
  let writes = ref(Maps.StringMap.empty);
  let writing = ref(Maps.StringMap.empty);
  let protected = ref(Maps.StringMap.empty);
  let get = k =>
    switch (Maps.StringMap.find(writes^, k)) {
    | Some((_, v)) => v
    | None => Option.map(find(k), ~f=snd)
    };
  let emit = (~at=stamp, ~track=true, k, v) => {
    writes := Maps.StringMap.set(writes^, ~key=k, ~data=(at, v));
    if (track) {
      writing := Maps.StringMap.set(writing^, ~key=k, ~data=());
    };
  };
  let find_st = k => Option.map(find(k), ~f=fst);
  switch (slide) {
  | None => List.iter(ops, ~f=((k, v)) => emit(k, v))
  | Some((anchor, label)) =>
    let f_st = find_st(anchor);
    let is_del = is_anchor_del(ops, anchor);
    if (HazelDB.is_own_newer(~writer, ~seq, f_st)) {
      ();
    } else if (Option.equal(HazelDB.stamp_equal, f_st, base_slide)
               || Option.is_none(f_st)
               && is_del) {
      List.iter(ops, ~f=((k, v)) => emit(k, v));
    } else if (live || HazelDB.is_own_earlier(~writer, ~seq, f_st)) {
      let chosen = is_del ? ops : full();
      List.iter(chosen, ~f=((k, v)) => emit(k, v));
    } else if (is_del) {
      protected := Maps.StringMap.set(protected^, ~key=anchor, ~data=());
    } else {
      Option.iter(
        recover_conflict(~get, ~writer, ~seq, ~anchor, ~label, full()),
        ~f=List.iter(~f=((k, v)) => emit(~track=false, k, v)),
      );
    };
  };
  Option.iter(
    meta,
    ~f=((mode, idx, value)) => {
      let mkey = meta_key(mode);
      let f_st = find_st(mkey);
      if (!(List.is_empty(ops) && HazelDB.is_own_newer(~writer, ~seq, f_st))) {
        let current = get(mkey);
        let merged =
          merge_index(
            ~protected=Maps.StringMap.mem(protected^),
            mode,
            idx,
            value,
            ~writing=Maps.StringMap.mem(writing^),
            base_meta,
            current,
          );
        if (!same_opt(current, Some(merged))) {
          let at =
            HazelDB.is_own_newer(~writer, ~seq, f_st)
              ? live ? (writer, next_seq()) : Option.value_exn(f_st) : stamp;
          emit(~at, ~track=false, mkey, Some(merged));
        };
      };
    },
  );
  Maps.StringMap.to_alist(writes^)
  |> List.map(~f=((k, (s, v))) => (k, s, v));
};

let replay_journal = (find, raw): list(HazelDB.write_op) => {
  let { writer, seq, slide, ops, full, meta } =
    raw |> Sexplib.Sexp.of_string |> journal_entry_of_sexp;
  let (slide_info, base_slide) =
    switch (slide) {
    | Some((a, l, b)) => (Some((a, l)), b)
    | None => (None, None)
    };
  let (meta_info, base_meta) =
    switch (meta) {
    | Some((mkey, bef, value)) =>
      let mode =
        List.find_exn([Scratch, Documentation], ~f=m =>
          String.equal(meta_key(m), mkey)
        );
      (
        Some((mode, index_of_sexp(Sexplib.Sexp.of_string(value)), value)),
        bef,
      );
    | None => (None, None)
    };
  plan_tx(
    ~live=false,
    ~writer,
    ~seq,
    ~next_seq=() => seq,
    ~find,
    ~base_slide,
    ~base_meta,
    ~slide=slide_info,
    ~ops,
    ~full=() => Option.value(full, ~default=ops),
    ~meta=meta_info,
  );
};

let load_store = callback =>
  HazelDB.kv_load_all(
    ~unreferenced=unreferenced_items,
    ~replay=replay_journal,
    callback,
  );

/* Submit one slide and/or slide-list transaction (Rules 1, 2, 4). */
let commit_tx =
    (
      ~mode,
      ~slide: option((string, string, string)),
      ~ops: list((string, option(string))),
      ~meta: option((option(string), index)),
      (),
    ) => {
  let mkey = meta_key(mode);
  let meta_encoded =
    Option.map(meta, ~f=((before, idx)) => (before, idx, encode(idx)));
  let meta_changed =
    Option.exists(meta_encoded, ~f=((before, _, v)) =>
      !same_opt(before, Some(v)) || HazelDB.kv_dirty(mkey)
    );
  if (!List.is_empty(ops) || meta_changed) {
    let id =
      switch (slide) {
      | Some((anchor, _, _)) => anchor
      | None => mkey
      };
    let read =
      (
        switch (slide) {
        | Some((anchor, _, _)) => [anchor]
        | None => []
        }
      )
      @ (Option.is_some(meta_encoded) ? [mkey] : []);
    let apply = (c: HazelDB.tx_ctx) =>
      plan_tx(
        ~live=true,
        ~writer=c.writer,
        ~seq=c.seq,
        ~next_seq=c.next_seq,
        ~find=c.found,
        ~base_slide=
          Option.bind(slide, ~f=((a, _, _)) =>
            Option.map(c.base(a), ~f=fst)
          ),
        ~base_meta=Option.bind(meta_encoded, ~f=((bef, _, _)) => bef),
        ~slide=Option.map(slide, ~f=((a, lbl, _)) => (a, lbl)),
        ~ops=c.ops,
        ~full=
          () =>
            switch (slide) {
            | Some((a, _, ch)) => full_slide(a, ch, ~get=c.view)
            | None => c.ops
            },
        ~meta=Option.map(meta_encoded, ~f=((_, idx, v)) => (mode, idx, v)),
      );
    let journal = (c: HazelDB.tx_ctx) => {
      let encode_entry = include_full =>
        sexp_of_journal_entry({
          writer: c.writer,
          seq: c.seq,
          slide:
            Option.map(slide, ~f=((a, lbl, _)) =>
              (a, lbl, Option.map(c.base(a), ~f=fst))
            ),
          ops: c.ops,
          full:
            include_full
              ? Option.map(slide, ~f=((a, _, ch)) =>
                  full_slide(a, ch, ~get=c.view)
                )
              : None,
          meta:
            Option.map(meta_encoded, ~f=((bef, _, v)) => (mkey, bef, v)),
        })
        |> Sexplib.Sexp.to_string;
      Option.is_some(slide)
        ? [encode_entry(true), encode_entry(false)]
        : [encode_entry(false)];
    };
    let cache =
      Option.value_map(meta_encoded, ~default=[], ~f=((_, _, v)) =>
        [(mkey, Some(v))]
      );
    HazelDB.kv_tx(~id, ~read, ~ops, ~cache, ~apply, ~journal, ());
  };
};

let forget_slide_ops = (mode, id) => {
  let key = program_key(mode, id);
  let chat = chat_key(mode, id);
  let ops =
    List.map(item_keys(key), ~f=k => (k, None))
    @ [(key, None), (chat, None)];
  Hashtbl.remove(content, key);
  Hashtbl.remove(last_saved_agent, chat);
  Hashtbl.remove(last_agent_save_ts, chat);
  (key, chat, ops);
};

/* Compute the updated index and any slides removed from the deck. */
let plan_index = (~initial=?, mode, meta: slide_meta) => {
  let mkey = meta_key(mode);
  let before_raw = HazelDB.kv_get(mkey);
  let before = decode(mode, before_raw);
  let old = Option.value_map(before, ~default=[], ~f=m => m.slots);
  let (slots, deleted) =
    if (List.equal(String.equal, labels(old), meta.names)) {
      (old, []);
    } else {
      let deleted =
        List.filter_map(old, ~f=((id, name)) =>
          List.mem(meta.names, name, ~equal=String.equal)
            ? None
            : {
              let (k, c, ops) = forget_slide_ops(mode, id);
              Some((k, name, c, ops));
            }
        );
      /* Two tabs can open the same built-in deck before its first save. */
      let original = Option.is_none(before);
      let initial = Option.value(initial, ~default=meta.names);
      let slot = name => {
        let fresh = () =>
          original && List.mem(initial, name, ~equal=String.equal)
            ? name : Id.to_string(Id.mk());
        (Option.value_or_thunk(id_of(old, name), ~default=fresh), name);
      };
      (List.map(meta.names, ~f=slot), deleted);
    };
  let index = {
    selected: meta.current,
    slots,
  };
  (before_raw, index, deleted);
};

let save_meta = (mode, meta) => {
  let (before_raw, index, deleted) = plan_index(mode, meta);
  let del_ops = List.concat_map(deleted, ~f=((_, _, _, ops)) => ops);
  let slide =
    switch (deleted) {
    | [(k, name, c, _)] => Some((k, name, c))
    | []
    | [_, _, ..._] => None
    };
  commit_tx(
    ~mode,
    ~slide,
    ~ops=del_ops,
    ~meta=Some((before_raw, index)),
    (),
  );
};

/* The next autosave can show the name assigned by the previous commit.
   Keep this tab's open editors, order and selection. */
let sync_names = (mode, deck: SlideDeck.t) =>
  switch (read_index(mode), read_index(~get=HazelDB.kv_committed, mode)) {
  | (Some(local), Some(disk))
      when
        !phys_equal(local, disk)
        && List.equal(
             String.equal,
             labels(local.slots),
             SlideDeck.names(deck),
           ) =>
    let slots =
      List.map(
        local.slots,
        ~f=((id, name)) => {
          let resolved = List.Assoc.find(disk.slots, id, ~equal=String.equal);
          (id, Option.value(resolved, ~default=name));
        },
      );
    if (Poly.equal(slots, local.slots)
        || !distinct_keys(mode, labels(slots))) {
      deck;
    } else {
      let before_raw = HazelDB.kv_get(meta_key(mode));
      commit_tx(
        ~mode,
        ~slide=None,
        ~ops=[],
        ~meta=
          Some((
            before_raw,
            {
              ...local,
              slots,
            },
          )),
        (),
      );
      {
        ...deck,
        slides:
          List.map2_exn(deck.slides, slots, ~f=(s, (_, name)) =>
            String.equal(s.name, name)
              ? s
              : {
                ...s,
                name,
              }
          ),
      };
    };
  | (None, None | Some(_))
  | (Some(_), None | Some(_)) => deck
  };

let plan_slide = (~autosave: bool, ~key, ~chat, sp: Slide.t) =>
  switch (sp.dormant, sp.kind) {
  | (true, _) => ([], (() => ()))
  | (false, Code({ editor, agent })) =>
    let delta = ref([]);
    let main = editor.editor.editor;
    let saved_prog =
      stage_items(
        ~delta,
        key,
        ~root=main.root,
        ~result=EvalResult.Model.persist(editor.result),
        main.state.zipper,
      );
    let last = previous(last_saved_agent, chat);
    let unchanged =
      !HazelDB.kv_dirty(key)
      && (
        switch (last) {
        | Some(prev) =>
          let prev: Agent.Model.t = prev;
          phys_equal(prev, agent)
          || phys_equal(prev.chat_system, agent.chat_system)
          && phys_equal(prev.prompting, agent.prompting)
          && Option.equal(
               Int.equal,
               prev.active_timeline_node,
               agent.active_timeline_node,
             )
          && Option.equal(
               Id.equal,
               prev.awaiting_response,
               agent.awaiting_response,
             );
        | None => false
        }
      );
    let busy =
      Option.is_some(agent.awaiting_response)
      || Option.is_some(agent.pending_dispatch_send);
    let now = JsUtil.timestamp();
    let recently =
      Option.exists(Hashtbl.find(last_agent_save_ts, chat), ~f=t =>
        Float.(now -. t < 10000.)
      );
    let save_chat =
      !unchanged && !(autosave && busy && recently && Option.is_some(last));
    if (save_chat) {
      let agent_val =
        Agent.Persistent.persist(agent)
        |> Agent.Persistent.sexp_of_t
        |> Sexplib.Sexp.to_string;
      delta := [(chat, Some(agent_val)), ...delta^];
      if (Option.is_none(saved_prog)) {
        Option.iter(HazelDB.kv_get(key), ~f=prog =>
          delta := [(key, Some(prog)), ...delta^]
        );
      };
    };
    let ops = List.rev(delta^);
    let after = () =>
      if (!List.is_empty(ops)) {
        Option.iter(saved_prog, ~f=remember(content, key));
        if (save_chat) {
          remember(last_saved_agent, chat, agent);
          if (!HazelDB.journaling()) {
            Hashtbl.set(last_agent_save_ts, ~key=chat, ~data=now);
          };
        };
      };
    (ops, after);
  | (false, Drv(model)) =>
    let value =
      DrvPersist(DerivationExerciseMode.Model.persist(model))
      |> sexp_of_kind_persistent(sexp_of_program)
      |> Sexplib.Sexp.to_string;
    if (HazelDB.kv_dirty(key)
        || !Option.equal(String.equal, HazelDB.kv_get(key), Some(value))
        || Option.is_some(HazelDB.kv_get(chat))) {
      let ops =
        List.map(item_keys(key), ~f=k => (k, None))
        @ [(chat, None), (key, Some(value))];
      (ops, (() => Hashtbl.remove(content, key)));
    } else {
      ([], (() => ()));
    };
  };

let save_one_slide = (~autosave, mode, sp: Slide.t) => {
  let key = slide_key(mode, sp.name);
  let chat = agent_key(mode, sp.name);
  let (ops, after) = plan_slide(~autosave, ~key, ~chat, sp);
  if (!List.is_empty(ops)) {
    commit_tx(
      ~mode,
      ~slide=Some((key, sp.name, chat)),
      ~ops,
      ~meta=None,
      (),
    );
    after();
  };
};

let save_selected =
    (~initial=?, ~autosave: bool, mode: mode, model: SlideDeck.t): unit => {
  let names = SlideDeck.names(model);
  let (before_raw, index, deleted) =
    plan_index(
      ~initial?,
      mode,
      {
        current: model.current,
        names,
      },
    );
  let sp = SlideDeck.current(model);
  let id = Option.value(id_of(index.slots, sp.name), ~default=sp.name);
  let key = program_key(mode, id);
  let chat = chat_key(mode, id);
  let (slide_ops, after) = plan_slide(~autosave, ~key, ~chat, sp);
  let del_ops = List.concat_map(deleted, ~f=((_, _, _, ops)) => ops);
  let ops = del_ops @ slide_ops;
  let slide =
    if (!List.is_empty(slide_ops)) {
      Some((key, sp.name, chat));
    } else {
      switch (deleted) {
      | [(k, name, c, _)] => Some((k, name, c))
      | []
      | [_, _, ..._] => None
      };
    };
  commit_tx(~mode, ~slide, ~ops, ~meta=Some((before_raw, index)), ());
  after();
};

let save_current = (~autosave, mode, model) =>
  save_selected(~autosave, mode, model);

let save_left = (mode: mode, ~from: SlideDeck.t, to_: SlideDeck.t): unit => {
  let left = SlideDeck.current(from);
  let left_unsaved =
    Store.off_screen_unsaved(
      ~from=(from.current, from.slides),
      (to_.current, to_.slides),
    );
  let changed =
    !
      List.equal(
        (a: Slide.t, b: Slide.t) => String.equal(a.name, b.name),
        from.slides,
        to_.slides,
      );
  /* A slide carried unchanged into the new deck can have an edit
     awaiting autosave. Save it in its own transaction first. */
  let left_unsaved =
    if (changed && List.mem(left_unsaved, left, ~equal=phys_equal)) {
      save_current(~autosave=false, mode, from);
      List.filter(left_unsaved, ~f=s => !phys_equal(s, left));
    } else {
      left_unsaved;
    };
  if (changed) {
    save_selected(
      ~initial=SlideDeck.names(from),
      ~autosave=false,
      mode,
      to_,
    );
    List.iter(left_unsaved, ~f=save_one_slide(~autosave=false, mode));
  } else {
    switch (left_unsaved) {
    | [] =>
      if (from.current != to_.current) {
        save_meta(
          mode,
          {
            current: to_.current,
            names: SlideDeck.names(to_),
          },
        );
      }
    | [first, ...rest] =>
      let (before_raw, index, _) =
        plan_index(
          mode,
          {
            current: to_.current,
            names: SlideDeck.names(to_),
          },
        );
      let key = slide_key(mode, first.name);
      let chat = agent_key(mode, first.name);
      let (ops, after) = plan_slide(~autosave=false, ~key, ~chat, first);
      let slide = List.is_empty(ops) ? None : Some((key, first.name, chat));
      commit_tx(~mode, ~slide, ~ops, ~meta=Some((before_raw, index)), ());
      after();
      List.iter(rest, ~f=save_one_slide(~autosave=false, mode));
    };
  };
  /* Undo can go back to before the slide was first opened: its placeholder
     will be hydrated from the store. */
  if (List.exists(to_.slides, ~f=sp =>
        sp.dormant && String.equal(sp.name, left.name)
      )) {
    save_one_slide(~autosave=false, mode, left);
  };
};

let load_slide = (~settings, mode: mode, name: string): Slide.t => {
  let code = editor => {
    let key = agent_key(mode, name);
    let agent =
      Option.map(load_agent(mode, name), ~f=Agent.Persistent.unpersist);
    Option.iter(agent, ~f=remember(last_saved_agent, key));
    Slide.mk_code(~name, ~editor, ~agent?, ());
  };
  switch (load_slide_kind(mode, name)) {
  | Some(CodePersist(((root, result, z) as stamp, saved))) =>
    remember(content, slide_key(mode, name), (stamp, saved));
    let editor = CellEditor.Model.mk(Editor.Model.mk(z, ~root));
    code({
      ...editor,
      result:
        try(EvalResult.Model.unpersist(result)) {
        | _ => EvalResult.Model.init
        },
    });
  | Some(DrvPersist(p)) =>
    Slide.{
      name,
      kind:
        Drv(
          DerivationExerciseMode.Model.unpersist(
            ~settings,
            ~instructor_mode=false,
            p,
            DerivationExercise.blank_spec(~title=name, ~module_name=name),
          ),
        ),
      dormant: false,
    }
  | None when Option.is_some(HazelDB.kv_get(slide_key(mode, name))) =>
    let editor = Slide.blank_editor();
    let main = editor.editor.editor;
    let stamp = (
      main.root,
      EvalResult.Model.persist(editor.result),
      main.state.zipper,
    );
    remember(content, slide_key(mode, name), (stamp, None));
    code(editor);
  | None =>
    switch (Init.find_documentation_drv_spec(name)) {
    | Some(spec) => Slide.mk_drv(~settings, name, spec)
    | None =>
      code(
        CellEditor.Model.unpersist(
          ~settings,
          Init.default_documentation_slide_name(name),
        ),
      )
    }
  };
};

let roster = (mode, ~default_names, ~default_current) =>
  Option.value(
    load_meta(mode),
    ~default={
      current: default_current,
      names: default_names,
    },
  );

let load_all =
    (
      mode: mode,
      ~settings,
      ~default_names: list(string),
      ~default_current: int,
    )
    : SlideDeck.t => {
  let { current, names } = roster(mode, ~default_names, ~default_current);
  {
    current,
    slides:
      List.mapi(
        ~f=
          (i, name) =>
            i == current
              ? load_slide(~settings, mode, name) : Slide.dormant_code(name),
        names,
      ),
  };
};

/* Swap the placeholder at [current] for the real slide, if dormant. */
let hydrate_current = (~settings, mode: mode, model: SlideDeck.t): SlideDeck.t => {
  let sp = SlideDeck.current(model);
  if (sp.dormant) {
    SlideDeck.replace_current(model, load_slide(~settings, mode, sp.name));
  } else {
    model;
  };
};

/* `restored`, a state from the undo history, with the assistant of each slide
   as it is now: in `live`, the page's slides of this mode if it shows them,
   and otherwise in storage. A slide that has another name in `live` is found by
   its place; the slides of a mode that is not shown keep their names. */
let with_present_chats =
    (mode: mode, ~live: option(SlideDeck.t), restored: SlideDeck.t)
    : SlideDeck.t => {
  let names = SlideDeck.names(restored);
  let present_names =
    Option.value_map(live, ~default=names, ~f=SlideDeck.names);
  let present_name = (i: int, name: string): string =>
    switch (List.nth(present_names, i)) {
    | Some(other)
        when
          List.length(present_names) == List.length(names)
          && !List.mem(present_names, name, ~equal=String.equal)
          && !List.mem(names, other, ~equal=String.equal) => other
    | Some(_)
    | None => name
    };
  let slide = (i: int, s: Slide.t): Slide.t =>
    switch (s.dormant, s.kind) {
    | (true, Code(_) | Drv(_))
    | (false, Drv(_)) => s
    | (false, Code({ editor, agent: _ })) =>
      let name = present_name(i, s.name);
      let loaded =
        Option.bind(live, ~f=(live: SlideDeck.t) =>
          List.find(live.slides, ~f=(l: Slide.t) =>
            !l.dormant && String.equal(l.name, name)
          )
        );
      let with_agent = (agent): Slide.t => {
        ...s,
        kind:
          Code({
            editor,
            agent,
          }),
      };
      switch (loaded) {
      | Some({ kind: Code(l), _ } as slide) =>
        /* The page's own slide if it is the same, so that save_left finds it
           unchanged */
        phys_equal(l.editor, editor) && String.equal(slide.name, s.name)
          ? slide : with_agent(l.agent)
      | Some({ kind: Drv(_), _ })
      | None =>
        with_agent(
          switch (load_agent(mode, name)) {
          | Some(p) => Agent.Persistent.unpersist(p)
          | None => Agent.Utils.init()
          },
        )
      };
    };
  {
    ...restored,
    slides: List.mapi(restored.slides, ~f=slide),
  };
};

/* Only explicit export recreates the monolithic persistent format. */
let export_all =
    (mode: mode, ~default_names: list(string), ~default_current: int): string => {
  let { current, names } = roster(mode, ~default_names, ~default_current);
  let code = (name, editor) => {
    let agent =
      Option.value_or_thunk(load_agent(mode, name), ~default=() =>
        Agent.Persistent.persist(Agent.Utils.init())
      );
    CodePersist({
      editor,
      agent,
    });
  };
  let slides =
    List.map(
      names,
      ~f=name => {
        let kind =
          switch (load_slide_kind(mode, name)) {
          | Some(CodePersist(((root, result, z), _))) =>
            let editor =
              Editor.Model.mk_persistent(PersistentZipper.persist(z), ~root);
            code(
              name,
              Some(
                CellEditor.Model.{
                  editor,
                  result,
                },
              ),
            );
          | Some(DrvPersist(p)) => DrvPersist(p)
          | None => code(name, None)
          };
        {
          name,
          kind,
        };
      },
    );
  (current, slides) |> sexp_of_export |> Sexplib.Sexp.to_string;
};

let import_all = (mode: mode, data: string): unit =>
  try({
    let (current, slides) = data |> Sexplib.Sexp.of_string |> export_of_sexp;
    let names = List.map(~f=(sp: exported_slide) => sp.name, slides);
    let meta = {
      current,
      names,
    };
    /* The same free-text names are allowed as in the editor. Reject a
       collision before making any changes. */
    if (!valid_roster(mode, meta)) {
      failwith("no selected slide, or overlapping slide keys");
    };
    let (_, index, deleted) = plan_index(mode, meta);
    HazelDB.kv_batch(() => {
      List.iter(deleted, ~f=((_, _, _, ops)) =>
        List.iter(ops, ~f=((k, v)) =>
          switch (v) {
          | Some(v) => HazelDB.kv_save(k, v)
          | None => HazelDB.kv_remove(k)
          }
        )
      );
      HazelDB.kv_save(meta_key(mode), encode(index));
      /* Even a placeholder replaces everything at its name. */
      List.iter(
        index.slots,
        ~f=((id, _)) => {
          let (_, _, ops) = forget_slide_ops(mode, id);
          List.iter(ops, ~f=((k, _)) => HazelDB.kv_remove(k));
        },
      );
      List.iter(
        slides,
        ~f=({ name, kind }) => {
          let id = Option.value(id_of(index.slots, name), ~default=name);
          let key = program_key(mode, id);
          switch (kind) {
          | CodePersist({ editor, agent }) =>
            switch (editor) {
            | None => ()
            | Some({ editor: { root, zipper }, result }) =>
              let delta = ref([]);
              let saved =
                stage_items(
                  ~delta,
                  key,
                  ~root,
                  ~result,
                  PersistentZipper.unpersist(~root, zipper),
                );
              List.iter(List.rev(delta^), ~f=((k, v)) =>
                switch (v) {
                | Some(v) => HazelDB.kv_save(k, v)
                | None => HazelDB.kv_remove(k)
                }
              );
              Option.iter(saved, ~f=remember(content, key));
            };
            save_agent_plain(mode, name, agent);
          | DrvPersist(p) =>
            write(
              key,
              sexp_of_kind_persistent(sexp_of_program),
              DrvPersist(p),
            )
          };
        },
      );
    });
  }) {
  | _ => print_endline("SlideStore.import_all: error")
  };
