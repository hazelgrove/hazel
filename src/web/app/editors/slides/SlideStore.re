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
[@deriving sexp]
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
   or if a conflicting deletion was protected. If the stored list is a newer one
   of this tab ([superseded]), it only gets what this transaction adds. */
let merge_index =
    (~superseded, ~protected, mode, requested, ~writing, before, found) => {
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
  if (!superseded
      && List.is_empty(protected)
      && Option.equal(String.equal, before, found)
      && List.for_all(requested.slots, ~f=s =>
           has(old, fst(s)) || supplies(s)
         )) {
    encode(requested);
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
        superseded
        || has(requested.slots, id)
        || List.mem(protected, program_key(mode, id), ~equal=String.equal)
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
      superseded || Option.equal(String.equal, before_active, Some(active))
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

/* One save: a slide that is written, slides that are deleted, and the list as
   this tab has it. Each slide comes with the stamp that this tab last knew. It
   is also what the close journal holds (Rule 3). */
[@deriving sexp]
type save = {
  writer: string,
  seq: int,
  slide: option((string, string, option(HazelDB.stamp))),
  deleted: list((string, option(HazelDB.stamp))),
  ops: list((string, option(string))),
  /* The whole written slide. Left out of the journal if it has no room. */
  full: option(list((string, option(string)))),
  mode,
  before: option(string),
  index,
};

/* The slides that [ops] deletes, which takes both keys of each */
let deleted_slides = ops => {
  let gone = k =>
    Option.exists(
      List.Assoc.find(ops, k, ~equal=String.equal),
      ~f=Option.is_none,
    );
  List.filter_map(ops, ~f=((k, _)) =>
    switch (parse_slide_key(k)) {
    | Some((mode, id)) when gone(k) && gone(chat_key(mode, id)) => Some(k)
    | Some(_)
    | None => None
    }
  );
};

/* Decide the IndexedDB writes for one save. Live saves overwrite on conflict
   with the whole slide (Rule 2); close journals keep a conflicting edit as a
   slide of its own, and do not delete what another tab has edited (Rule 3). */
let plan_save = (~live, ~next_seq, ~find, save): list(HazelDB.write_op) => {
  let { writer, seq, mode, ops, index, _ } = save;
  let full = () => Option.value(save.full, ~default=ops);
  let writes = ref(Maps.StringMap.empty);
  let writing = Hash_set.create((module String));
  let get = k =>
    switch (Maps.StringMap.find(writes^, k)) {
    | Some((_, v)) => v
    | None => Option.map(find(k), ~f=snd)
    };
  let emit = (~at=(writer, seq), ~track=true, (k, v)) => {
    writes := Maps.StringMap.set(writes^, ~key=k, ~data=(at, v));
    if (track) {
      Hash_set.add(writing, k);
    };
  };
  let stamp_of = k => Option.map(find(k), ~f=fst);
  let superseded = k => HazelDB.is_own_newer(~writer, ~seq, stamp_of(k));
  let unchanged = (k, base) =>
    Option.equal(HazelDB.stamp_equal, stamp_of(k), base);
  let (deleted, protected) =
    List.partition_tf(save.deleted, ~f=((k, base)) =>
      !superseded(k)
      && (
        live
        || unchanged(k, base)
        || Option.is_none(stamp_of(k))
        || HazelDB.is_own_earlier(~writer, ~seq, stamp_of(k))
      )
    );
  /* As stored. A definition can be shared by both tabs' versions. */
  let keys_of =
    List.concat_map(~f=((k, _)) =>
      [k, ...item_keys(~get, k)]
      @ (
        parse_slide_key(k)
        |> Option.map(~f=((mode, id)) => chat_key(mode, id))
        |> Option.to_list
      )
    );
  let mem = (keys, (k, _)) => List.mem(keys, k, ~equal=String.equal);
  let deletions = List.filter(ops, ~f=mem(keys_of(deleted)));
  let ops = List.filter(ops, ~f=op => !mem(keys_of(protected), op));
  switch (save.slide) {
  | None => List.iter(ops, ~f=emit)
  | Some((key, _, _)) when superseded(key) => List.iter(deletions, ~f=emit)
  | Some((key, _, base)) when unchanged(key, base) =>
    List.iter(ops, ~f=emit)
  | Some((key, _, _))
      when live || HazelDB.is_own_earlier(~writer, ~seq, stamp_of(key)) =>
    List.iter(ops @ full(), ~f=emit)
  | Some((anchor, label, _)) =>
    List.iter(deletions, ~f=emit);
    Option.iter(
      recover_conflict(~get, ~writer, ~seq, ~anchor, ~label, full()),
      ~f=List.iter(~f=emit(~track=false)),
    );
  };
  let mkey = meta_key(mode);
  let current = get(mkey);
  let merged =
    merge_index(
      ~superseded=superseded(mkey),
      ~protected=List.map(protected, ~f=fst),
      mode,
      index,
      ~writing=Hash_set.mem(writing),
      save.before,
      current,
    );
  if (!same_opt(current, Some(merged))) {
    let at =
      switch (stamp_of(mkey)) {
      | Some(newer) when superseded(mkey) =>
        live ? (writer, next_seq()) : newer
      | Some(_)
      | None => (writer, seq)
      };
    emit(~at, ~track=false, (mkey, Some(merged)));
  };
  Maps.StringMap.to_alist(writes^)
  |> List.map(~f=((k, (s, v))) => (k, s, v));
};

let replay_journal = (find, raw) => {
  let save = raw |> Sexplib.Sexp.of_string |> save_of_sexp;
  plan_save(~live=false, ~next_seq=() => save.seq, ~find, save);
};

let load_store = callback =>
  HazelDB.kv_load_all(
    ~unreferenced=unreferenced_items,
    ~replay=replay_journal,
    callback,
  );

/* Submit one save, of a slide or only of the list (Rules 1, 2, 4). */
let commit = (~slide=?, mode, index, ops) => {
  let mkey = meta_key(mode);
  let value = Some(encode(index));
  if (!List.is_empty(ops)
      || !same_opt(HazelDB.kv_get(mkey), value)
      || HazelDB.kv_dirty(mkey)) {
    let save = (c: HazelDB.tx_ctx) => {
      let known = k => Option.map(c.base(k), ~f=fst);
      {
        writer: c.writer,
        seq: c.seq,
        slide: Option.map(slide, ~f=((k, name, _)) => (k, name, known(k))),
        deleted: List.map(deleted_slides(c.ops), ~f=k => (k, known(k))),
        ops: c.ops,
        full:
          Option.map(slide, ~f=((k, _, chat)) =>
            full_slide(k, chat, ~get=c.view)
          ),
        mode,
        before: c.before(mkey),
        index: Option.value(decode(mode, c.view(mkey)), ~default=index),
      };
    };
    let journal = c => {
      let save = save(c);
      let text = save => Sexplib.Sexp.to_string(sexp_of_save(save));
      [text(save)]
      @ (
        Option.is_some(slide)
          ? [
            text({
              ...save,
              full: None,
            }),
          ]
          : []
      );
    };
    let id = Option.value_map(slide, ~default=mkey, ~f=((k, _, _)) => k);
    HazelDB.kv_tx(
      ~id,
      ~read=[id, mkey, ...deleted_slides(ops)],
      ~ops,
      ~cache=[(mkey, value)],
      ~apply=
        c =>
          plan_save(
            ~live=true,
            ~next_seq=c.next_seq,
            ~find=c.found,
            save(c),
          ),
      ~journal,
      (),
    );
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
  ops;
};

/* The updated index, and what deletes the slides it no longer has. */
let plan_index = (~initial=?, mode, meta: slide_meta) => {
  let before = read_index(mode);
  let old = Option.value_map(before, ~default=[], ~f=m => m.slots);
  let (slots, deleted) =
    if (List.equal(String.equal, labels(old), meta.names)) {
      (old, []);
    } else {
      let deleted =
        List.concat_map(old, ~f=((id, name)) =>
          List.mem(meta.names, name, ~equal=String.equal)
            ? [] : forget_slide_ops(mode, id)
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
  (index, deleted);
};

let save_meta = (mode, meta) => {
  let (index, deleted) = plan_index(mode, meta);
  commit(mode, index, deleted);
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
      commit(
        mode,
        {
          ...local,
          slots,
        },
        [],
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

/* Save the list of [deck] and, of its slides, [sp]. */
let save_slide = (~initial=?, ~autosave, mode, deck: SlideDeck.t, sp: Slide.t) => {
  let (index, deleted) =
    plan_index(
      ~initial?,
      mode,
      {
        current: deck.current,
        names: SlideDeck.names(deck),
      },
    );
  let id = Option.value(id_of(index.slots, sp.name), ~default=sp.name);
  let key = program_key(mode, id);
  let chat = chat_key(mode, id);
  let (ops, after) = plan_slide(~autosave, ~key, ~chat, sp);
  let slide = List.is_empty(ops) ? None : Some((key, sp.name, chat));
  commit(~slide?, mode, index, deleted @ ops);
  after();
};

let save_current = (~autosave, mode, deck) =>
  save_slide(~autosave, mode, deck, SlideDeck.current(deck));

let save_left = (mode: mode, ~from: SlideDeck.t, to_: SlideDeck.t): unit => {
  let left = SlideDeck.current(from);
  let save = (~initial=?) => save_slide(~initial?, ~autosave=false, mode);
  let left_unsaved =
    Store.off_screen_unsaved(
      ~from=(from.current, from.slides),
      (to_.current, to_.slides),
    );
  if (!List.equal(String.equal, SlideDeck.names(from), SlideDeck.names(to_))) {
    /* A slide carried unchanged into the new deck can have an edit
       awaiting autosave. Save it in its own transaction first. */
    let (carried, left_unsaved) =
      List.partition_tf(left_unsaved, ~f=phys_equal(left));
    List.iter(carried, ~f=save(from));
    save(~initial=SlideDeck.names(from), to_, SlideDeck.current(to_));
    List.iter(left_unsaved, ~f=save(to_));
  } else if (List.is_empty(left_unsaved)) {
    if (from.current != to_.current) {
      save_meta(
        mode,
        {
          current: to_.current,
          names: SlideDeck.names(to_),
        },
      );
    };
  } else {
    List.iter(left_unsaved, ~f=save(to_));
  };
  /* Undo can go back to before the slide was first opened: its placeholder
     will be hydrated from the store. */
  if (List.exists(to_.slides, ~f=sp =>
        sp.dormant && String.equal(sp.name, left.name)
      )) {
    save(to_, left);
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
    let (index, deleted) = plan_index(mode, meta);
    HazelDB.kv_batch(() => {
      List.iter(deleted, ~f=((k, _)) => HazelDB.kv_remove(k));
      HazelDB.kv_save(meta_key(mode), encode(index));
      /* Even a placeholder replaces everything at its name. */
      List.iter(index.slots, ~f=((id, _)) => {
        List.iter(forget_slide_ops(mode, id), ~f=((k, _)) =>
          HazelDB.kv_remove(k)
        )
      });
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
