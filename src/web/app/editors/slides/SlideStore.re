open Util;
open Poly;

[@deriving sexp]
type code_persistent = {
  editor: option(CellEditor.Model.persistent),
  agent: Agent.Persistent.t,
};

[@deriving sexp]
type kind_persistent =
  | CodePersist(code_persistent)
  | DrvPersist(DerivationExerciseMode.Model.persistent);

[@deriving sexp]
type exported_slide = {
  name: string,
  kind: kind_persistent,
};

[@deriving sexp]
type export = (int, list(exported_slide));

/* Per-slide IndexedDB persistence. Each scratchpad's editor and agent
   data is stored as separate HazelDB KV keys, so autosave only writes
   the current slide.

   Key layout:
     <prefix>:_meta         → slide_meta (current_index, names)
     <prefix>:<name>        → kind_persistent
     <prefix>:<name>:agent  → Agent.Persistent.t */
[@deriving (show({ with_path: false }), sexp, yojson)]
type slide_meta = {
  current: int,
  names: list(string),
};

let meta_key = (prefix: string): string => prefix ++ ":_meta";
let slide_key = (prefix: string, name: string): string =>
  prefix ++ ":" ++ name;
let agent_key = (prefix: string, name: string): string =>
  prefix ++ ":" ++ name ++ ":agent";

/* Whether a slide newly called `name` would write over nothing of the slides
   `names`. Distinct names are not enough: "_meta" is the roster's key, and
   "A:agent" that of A's conversation. Every new name is to pass this. */
let keys_are_free =
    (prefix: string, ~names: list(string), name: string): bool => {
  let keys = name => [slide_key(prefix, name), agent_key(prefix, name)];
  let used = [meta_key(prefix), ...List.concat_map(names, ~f=keys)];
  !List.exists(keys(name), ~f=List.mem(used, ~equal=String.equal));
};

let save_meta = (prefix: string, m: slide_meta): unit => {
  let key = meta_key(prefix);
  let serialized = m |> sexp_of_slide_meta |> Sexplib.Sexp.to_string;
  HazelDB.kv_save(key, serialized);
};

let load_meta = (prefix: string): option(slide_meta) =>
  switch (HazelDB.kv_get(meta_key(prefix))) {
  | Some(data) =>
    try(Some(data |> Sexplib.Sexp.of_string |> slide_meta_of_sexp)) {
    | _ => None
    }
  | None => None
  };

let save_slide_kind =
    (prefix: string, name: string, kind: kind_persistent): unit => {
  let key = slide_key(prefix, name);
  let serialized =
    kind |> sexp_of_kind_persistent |> Sexplib.Sexp.to_string;
  HazelDB.kv_save(key, serialized);
};

let load_slide_kind = (prefix, name) =>
  Option.bind(HazelDB.kv_get(slide_key(prefix, name)), ~f=data =>
    try(Some(data |> Sexplib.Sexp.of_string |> kind_persistent_of_sexp)) {
    | _ => None
    }
  );

let save_agent =
    (prefix: string, name: string, agent: Agent.Persistent.t): unit => {
  let key = agent_key(prefix, name);
  let serialized =
    agent |> Agent.Persistent.sexp_of_t |> Sexplib.Sexp.to_string;
  HazelDB.kv_save(key, serialized);
};

let load_agent = (prefix: string, name: string): option(Agent.Persistent.t) =>
  switch (HazelDB.kv_get(agent_key(prefix, name))) {
  | Some(data) =>
    try(Some(data |> Sexplib.Sexp.of_string |> Agent.Persistent.t_of_sexp)) {
    | _ => None
    }
  | None => None
  };

/* Change-gate for agent saves: serializing a long conversation on
   every editor autosave is the expensive part, so skip when the agent
   model is physically unchanged (edits rebuild the scratchpad record
   but reuse the agent field). */
let last_saved_agent: Hashtbl.t(string, Agent.Model.t) =
  Hashtbl.create(~size=8, (module String));
let last_agent_save_ts: Hashtbl.t(string, float) =
  Hashtbl.create(~size=8, (module String));

let save_slide = (~autosave: bool, prefix: string, sp: Slide.t): unit =>
  switch (sp.dormant, sp.kind) {
  | (true, _) => () /* never write a placeholder over the stored slide */
  | (false, Code({ editor, agent })) =>
    switch (CellEditor.Model.persist(editor)) {
    | e =>
      /* The slide blob carries the editor only; the conversation
         lives solely under the :agent key (it used to be embedded
         here TOO, doubling every write and boot deserialization). */
      save_slide_kind(
        prefix,
        sp.name,
        CodePersist({
          editor: Some(e),
          agent: Agent.Persistent.persist(Agent.Utils.init()),
        }),
      )
    };
    let agent_key_str = slide_key(prefix, sp.name);
    /* the agent model changes on every streamed chunk, so a physical
       equality gate saved (and serialized, several MB) many times a
       second while the model spoke; gate on the fields that persist */
    let unchanged =
      switch (Hashtbl.find(last_saved_agent, agent_key_str)) {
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
      };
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
    if (!unchanged && !(autosave && busy && recently)) {
      save_agent(prefix, sp.name, Agent.Persistent.persist(agent));
      /* A journaled save is not in the store: the page may only have been
         hidden. Whatever it holds then has to be saved, also what was in the
         store before, or a reload would bring the journaled one back. */
      if (HazelDB.journaling^) {
        Hashtbl.remove(last_saved_agent, agent_key_str);
        Hashtbl.remove(last_agent_save_ts, agent_key_str);
      } else {
        Hashtbl.set(last_saved_agent, ~key=agent_key_str, ~data=agent);
        Hashtbl.set(last_agent_save_ts, ~key=agent_key_str, ~data=now);
      };
    };
  | (false, Drv(model)) =>
    save_slide_kind(prefix, sp.name, DrvPersist(DerivationExerciseMode.Model.persist(model)))
  };

let save_current = (~autosave: bool, prefix: string, model: SlideDeck.t): unit => {
  let names = SlideDeck.names(model);
  save_meta(
    prefix,
    {
      current: model.current,
      names,
    },
  );
  save_slide(
    ~autosave,
    prefix,
    SlideDeck.current(model),
  );
};

let save_left = (prefix: string, ~from: SlideDeck.t, to_: SlideDeck.t): unit => {
  Store.off_screen_unsaved(
    ~from=(from.current, from.slides),
    (to_.current, to_.slides),
  )
  |> List.iter(~f=save_slide(~autosave=false, prefix));
  /* Undo can go back to before the slide was first opened: its placeholder
     will be hydrated from the store. */
  let left = SlideDeck.current(from);
  if (List.exists(to_.slides, ~f=sp =>
        sp.dormant && String.equal(sp.name, left.name)
      )) {
    save_slide(~autosave=false, prefix, left);
  };
};

let load_slide =
    (~settings, prefix: string, name: string): Slide.t => {
  switch (load_slide_kind(prefix, name)) {
  | Some(CodePersist({ editor: e, agent })) =>
    let agent = Option.value(load_agent(prefix, name), ~default=agent);
    Slide.{
      name,
      kind:
        Code({
          editor:
            (
              switch (e) {
              | Some(e) => e
              | None => Init.default_documentation_slide_name(name)
              }
            )
            |> CellEditor.Model.unpersist(~settings),
          agent: Agent.Persistent.unpersist(agent),
        }),
      dormant: false,
    };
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
  | None =>
    /* No persisted data for this slide. If the name matches a Drv
       documentation slide, seed it as a derivation scratchpad from the
       registered spec. Otherwise fall back to a code slide (either the
       named documentation slide, or an empty code scratchpad). */
    switch (Init.find_documentation_drv_spec(name)) {
    | Some(spec) => Slide.mk_drv(~settings, name, spec)
    | None =>
      let agent =
        switch (load_agent(prefix, name)) {
        | Some(p) => Agent.Persistent.unpersist(p)
        | None => Agent.Utils.init()
        };
      Slide.{
        name,
        kind:
          Code({
            editor:
              Init.default_documentation_slide_name(name)
              |> CellEditor.Model.unpersist(~settings),
            agent,
          }),
        dormant: false,
      };
    }
  };
};

let roster = (prefix, ~default_names, ~default_current) =>
  Option.value(load_meta(prefix), ~default={current: default_current, names: default_names});

let load_all =
    (
      prefix: string,
      ~settings,
      ~default_names: list(string),
      ~default_current: int,
    )
    : SlideDeck.t => {
  let {current, names} = roster(prefix, ~default_names, ~default_current);
  {
    current,
    slides:
      List.mapi(
        ~f=
          (i, name) =>
            i == current
              ? load_slide(~settings, prefix, name)
              : Slide.dormant_code(name),
        names,
      ),
  };
};

/* Swap the placeholder at [current] for the real slide, if dormant. */
let hydrate_current = (~settings, prefix: string, model: SlideDeck.t): SlideDeck.t => {
  let sp = SlideDeck.current(model);
  if (sp.dormant) {
    SlideDeck.replace_current(model, load_slide(~settings, prefix, sp.name));
  } else {
    model;
  };
};

/* `restored`, a state from the undo history, with the assistant of each slide
   as it is now: in `live`, the page's slides of this mode if it shows them,
   and otherwise in storage. A slide that has another name in `live` is found by
   its place; the slides of a mode that is not shown keep their names. */
let with_present_chats =
    (prefix: string, ~live: option(SlideDeck.t), restored: SlideDeck.t): SlideDeck.t => {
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
          switch (load_agent(prefix, name)) {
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

/* Serialize all slides into the monolithic export format. */
let export_all =
    (prefix: string, ~default_names: list(string), ~default_current: int)
    : string => {
  let {current, names} = roster(prefix, ~default_names, ~default_current);
  let slides =
    List.map(names, ~f=name => {
      let kind =
        switch (load_slide_kind(prefix, name)) {
        | Some(DrvPersist(_) as kind) => kind
        | Some(CodePersist({editor, agent})) =>
          CodePersist({editor, agent: Option.value(load_agent(prefix, name), ~default=agent)})
        | None =>
          let agent = Option.value_or_thunk(load_agent(prefix, name), ~default=() =>
            Agent.Persistent.persist(Agent.Utils.init())
          );
          CodePersist({editor: None, agent});
        };
      {name, kind};
    });
  (current, slides) |> sexp_of_export |> Sexplib.Sexp.to_string;
};

/* Deserialize monolithic export format and distribute to per-slide keys. */
let import_all = (prefix: string, data: string): unit =>
  try({
    let persistent: export =
      data |> Sexplib.Sexp.of_string |> export_of_sexp;
    let (current, slides) = persistent;
    let names =
      List.map(~f=(sp: exported_slide) => sp.name, slides);
    save_meta(
      prefix,
      {
        current,
        names,
      },
    );
    List.iter(
      ~f=
        (sp: exported_slide) =>
          switch (sp.kind) {
          | CodePersist({ editor, agent }) as kind =>
            if (Option.is_some(editor)) {
              save_slide_kind(prefix, sp.name, kind);
            };
            save_agent(prefix, sp.name, agent);
          | DrvPersist(_) as k => save_slide_kind(prefix, sp.name, k)
          },
      slides,
    );
  }) {
  | _ => print_endline("SlideStore.import_all: error")
  };
