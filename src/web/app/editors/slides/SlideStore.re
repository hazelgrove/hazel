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

let write = (~guard=?, ~dependencies=?, key, encode, value) =>
  HazelDB.kv_save(
    ~guard?,
    ~dependencies?,
    key,
    value |> encode |> Sexplib.Sexp.to_string,
  );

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
let clear_items = key => List.iter(item_keys(key), ~f=HazelDB.kv_remove);

/* If a conversation is the only thing edited after another tab
   deletes a slide, it must bring the program back too. Capture its
   list now, but decode it only if there is a conflict. */
let save_agent = (mode, name, agent) => {
  let key = slide_key(mode, name);
  let raw = HazelDB.kv_get(key);
  write(
    ~guard=key,
    ~dependencies=() => item_keys(~get=_ => raw, key),
    agent_key(mode, name),
    Agent.Persistent.sexp_of_t,
    agent,
  );
};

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
let replace_items = key => {
  let unreadable = () => {
    let raw = Option.value_exn(HazelDB.kv_get(key));
    let (_, ids) = leftovers(~get=HazelDB.kv_get, HazelDB.kv_keys());
    write(
      backup_prefix ++ Id.to_string(Id.mk()),
      sexp_of_backup,
      (key, raw, ids),
    );
  };
  List.iter(item_keys(~unreadable, key), ~f=HazelDB.kv_remove);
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
let save_items = (mode, name, ~root, ~result, z) => {
  let key = slide_key(mode, name);
  let stamp = (root, result, z);
  let last = previous(content, key);
  let unchanged = (((_, _, old) as s, saved)) =>
    stamp_equal(s, stamp)
    /* A recovery is a preview until the program changes. Do not
       replace the remaining definitions on an autosave or a move. */
    || Option.is_none(saved)
    && Poly.equal(Zipper.zip(old), Zipper.zip(z));
  if (HazelDB.kv_journaled(key) || !Option.exists(last, ~f=unchanged)) {
    let prev = Option.bind(last, ~f=snd);
    if (Option.is_none(prev)) {
      replace_items(key);
    };
    let (items, saved) = ItemPersist.save(~store=item_store, ~prev, z);
    let value =
      CodePersist({
        root,
        result,
        items,
      })
      |> sexp_of_kind_persistent(sexp_of_program)
      |> Sexplib.Sexp.to_string;
    HazelDB.kv_save(
      ~dependencies=() => ItemPersist.keys(items),
      ~guard=agent_key(mode, name),
      key,
      value,
    );
    remember(content, key, (stamp, Some(saved)));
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

let save_drv = (mode, name, p) => {
  let key = slide_key(mode, name);
  clear_items(key);
  Hashtbl.remove(content, key);
  HazelDB.kv_remove(agent_key(mode, name));
  write(key, sexp_of_kind_persistent(sexp_of_program), DrvPersist(p));
};

/* Change-gate for agent saves: serializing a long conversation on
   every editor autosave is the expensive part, so skip when the agent
   model is physically unchanged (edits rebuild the slide record
   but reuse the agent field). */
let last_saved_agent: Hashtbl.t(string, (string, Agent.Model.t)) =
  Hashtbl.create(~size=8, (module String));
let last_agent_save_ts: Hashtbl.t(string, float) =
  Hashtbl.create(~size=8, (module String));

/* Only exact keys belong to a slide. Its name may itself end with
   ":agent", or be the beginning of any number of other slide names. */
let forget_slide = (mode, name) => {
  let key = slide_key(mode, name);
  let chat = agent_key(mode, name);
  clear_items(key);
  HazelDB.kv_remove(key);
  HazelDB.kv_remove(chat);
  Hashtbl.remove(content, key);
  Hashtbl.remove(last_saved_agent, chat);
  Hashtbl.remove(last_agent_save_ts, chat);
};

let encode = m => Sexplib.Sexp.to_string(sexp_of_index(m));
let has = slots => List.Assoc.mem(slots, ~equal=String.equal);
let labels = slots => List.map(slots, ~f=snd);

/* Apply membership changes by id. A deleted slide comes back only if
   this transaction writes it. A later save from the tab that got a
   different name still identifies its slide by the original id. */
let reconcile = (mode, requested, value, ~writing, before, found) => {
  /* A coalesced save can include changes from before the last local
     list change. Its puts and removals still belong to this save. */
  let changed = id =>
    writing(program_key(mode, id)) || writing(chat_key(mode, id));
  /* Only the initial deck can introduce unopened built-ins. Later
     additions have their own ids and must supply their contents. */
  let supplies = ((id, name)) =>
    changed(id) || Option.is_none(before) && String.equal(id, name);
  if (Option.equal(String.equal, before, found)
      && (
        Option.is_some(before) || List.for_all(requested.slots, ~f=supplies)
      )) {
    value;
  } else {
    let old =
      Option.value_map(decode(mode, before), ~default=[], ~f=m => m.slots);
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
        has(requested.slots, id) || !has(old, id) && !changed(id)
      );
    let rec add = (slots, pending) =>
      switch (pending) {
      | [] => slots
      | [(id, name), ...later] =>
        if (has(slots, id) || !supplies((id, name))) {
          add(slots, later);
        } else {
          let is_free = keys_are_free(mode, ~names=labels(slots));
          let prefix =
            String.is_prefix(name, ~prefix="Derivation ")
              ? "Derivation" : "Scratchpad";
          let name = is_free(name) ? name : next_name(~is_free, prefix);
          /* A later slide can already be on disk if this one was
             refused or coalesced with a more recent edit. */
          let (left, right) =
            List.split_while(slots, ~f=((k, _)) => !has(later, k));
          add(left @ [(id, name), ...right], later);
        }
      };
    let slots = add(kept, requested.slots);
    /* A selection in a stale tab may have disappeared. */
    let position = id =>
      List.findi(slots, ~f=(_, (k, _)) => String.equal(k, id))
      |> Option.map(~f=fst);
    let selected =
      Option.value_or_thunk(position(active), ~default=() =>
        List.nth(disk.slots, disk.selected)
        |> Option.bind(~f=((k, _)) => position(k))
        |> Option.value(~default=0)
      );
    encode({
      selected,
      slots,
    });
  };
};

/* At startup a list carries its local before and after, exactly as
   for a live write. A chat can follow edits to the program, but cannot
   be attached to an unreadable replacement. */
let load_store = callback => {
  let replay_list = (~get, ~writing, key, before, value) => {
    let mode =
      List.find_exn([Scratch, Documentation], ~f=m =>
        String.equal(meta_key(m), key)
      );
    let meta = index_of_sexp(Sexplib.Sexp.of_string(value));
    List.iter(
      meta.slots,
      ~f=((id, _)) => {
        let program = program_key(mode, id);
        if (writing(chat_key(mode, id))
            && !writing(program)
            && Option.is_some(get(program))
            && Option.is_none(stored(~get, program))) {
          failwith("unreadable slide");
        };
      },
    );
    reconcile(mode, meta, value, ~writing, before, get(key));
  };
  HazelDB.kv_load_all(
    ~unreferenced=unreferenced_items,
    ~replay_list,
    callback,
  );
};

let write_index = (mode, index) => {
  let value = encode(index);
  HazelDB.kv_save(
    ~reconcile=reconcile(mode, index, value),
    meta_key(mode),
    value,
  );
};

let save_list = (~initial=?, mode, meta: slide_meta) =>
  HazelDB.kv_batch(() => {
    let before = read_index(mode);
    let old = Option.value_map(before, ~default=[], ~f=m => m.slots);
    let update = () => {
      List.iter(old, ~f=((_, name)) =>
        if (!List.mem(meta.names, name, ~equal=String.equal)) {
          forget_slide(mode, name);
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
      List.map(meta.names, ~f=slot);
    };
    let slots =
      List.equal(String.equal, labels(old), meta.names) ? old : update();
    write_index(
      mode,
      {
        selected: meta.current,
        slots,
      },
    );
  });

let save_meta = (mode, meta) => save_list(mode, meta);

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
      write_index(
        mode,
        {
          ...local,
          slots,
        },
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

let save_slide = (~autosave: bool, mode: mode, sp: Slide.t): unit =>
  switch (sp.dormant, sp.kind) {
  | (true, _) => () /* never write a placeholder over the stored slide */
  | (false, Code({ editor, agent })) =>
    let main = editor.editor.editor;
    save_items(
      mode,
      sp.name,
      ~root=main.root,
      ~result=EvalResult.Model.persist(editor.result),
      main.state.zipper,
    );
    let agent_key_str = agent_key(mode, sp.name);
    let last = previous(last_saved_agent, agent_key_str);
    /* the agent model changes on every streamed chunk, so a physical
       equality gate saved (and serialized, several MB) many times a
       second while the model spoke; gate on the fields that persist */
    let unchanged =
      !HazelDB.kv_journaled(agent_key_str)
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
    /* while the agent works (tools landing every few hundred ms) one save
       per 10 s is enough; the final save comes when it goes idle */
    let busy =
      Option.is_some(agent.awaiting_response)
      || Option.is_some(agent.pending_dispatch_send);
    let now = JsUtil.timestamp();
    let recently =
      Option.exists(Hashtbl.find(last_agent_save_ts, agent_key_str), ~f=t =>
        Float.(now -. t < 10000.)
      );
    if (!unchanged && !(autosave && busy && recently && Option.is_some(last))) {
      save_agent(mode, sp.name, Agent.Persistent.persist(agent));
      remember(last_saved_agent, agent_key_str, agent);
      if (!HazelDB.journaling()) {
        Hashtbl.set(last_agent_save_ts, ~key=agent_key_str, ~data=now);
      };
    };
  | (false, Drv(model)) =>
    save_drv(mode, sp.name, DerivationExerciseMode.Model.persist(model))
  };

let save_selected =
    (~initial=?, ~autosave: bool, mode: mode, model: SlideDeck.t): unit =>
  HazelDB.kv_batch(() => {
    let names = SlideDeck.names(model);
    save_list(
      ~initial?,
      mode,
      {
        current: model.current,
        names,
      },
    );
    save_slide(~autosave, mode, SlideDeck.current(model));
  });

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
     awaiting autosave. A conflict on that edit must not veto an
     independent addition when the journal is replayed. */
  let left_unsaved =
    if (changed && List.mem(left_unsaved, left, ~equal=phys_equal)) {
      save_current(~autosave=false, mode, from);
      List.filter(left_unsaved, ~f=s => !phys_equal(s, left));
    } else {
      left_unsaved;
    };
  HazelDB.kv_batch(() => {
    if (changed) {
      save_selected(
        ~initial=SlideDeck.names(from),
        ~autosave=false,
        mode,
        to_,
      );
    } else if (from.current != to_.current || !List.is_empty(left_unsaved)) {
      save_meta(
        mode,
        {
          current: to_.current,
          names: SlideDeck.names(to_),
        },
      );
    };
    List.iter(left_unsaved, ~f=save_slide(~autosave=false, mode));
    /* Undo can go back to before the slide was first opened: its placeholder
       will be hydrated from the store. */
    if (List.exists(to_.slides, ~f=sp =>
          sp.dormant && String.equal(sp.name, left.name)
        )) {
      save_slide(~autosave=false, mode, left);
    };
  });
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
    HazelDB.kv_batch(() => {
      save_meta(mode, meta);
      /* Even a placeholder replaces everything at its name. */
      List.iter(names, ~f=forget_slide(mode));
      List.iter(slides, ~f=({ name, kind }) =>
        switch (kind) {
        | CodePersist({ editor, agent }) =>
          switch (editor) {
          | None => ()
          | Some({ editor: { root, zipper }, result }) =>
            save_items(
              mode,
              name,
              ~root,
              ~result,
              PersistentZipper.unpersist(~root, zipper),
            )
          };
          save_agent(mode, name, agent);
        | DrvPersist(p) => save_drv(mode, name, p)
        }
      );
    });
  }) {
  | _ => print_endline("SlideStore.import_all: error")
  };
