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

/* Per-slide IndexedDB persistence. Each slide's editor and agent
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

let meta_key = (mode: mode): string => prefix(mode) ++ ":_meta";
let slide_key = (mode: mode, name: string): string =>
  prefix(mode) ++ ":" ++ name;
let agent_key = (mode: mode, name: string): string =>
  slide_key(mode, name) ++ ":agent";

let slide_keys = (mode, name) => [
  slide_key(mode, name),
  agent_key(mode, name),
];
let roster_keys = (mode, names) => [
  meta_key(mode),
  ...List.concat_map(names, ~f=slide_keys(mode)),
];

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

/* Unlike Store.F, a missing value here has no single default. An unopened
   slide can use its source, or stay unopened even during export. */
let read = (key, decode) =>
  Option.bind(HazelDB.kv_get(key), ~f=Store.decode(decode));

let write = (key, encode, value) =>
  HazelDB.kv_save(key, value |> encode |> Sexplib.Sexp.to_string);

let save_meta = (mode, meta) =>
  write(meta_key(mode), sexp_of_slide_meta, meta);

/* A roster from a file or the browser's store must select a slide and
   keep every slide, conversation and the roster itself under distinct keys. */
let valid_roster = (mode, { current, names }) =>
  current >= 0
  && current < List.length(names)
  && !List.contains_dup(roster_keys(mode, names), ~compare=String.compare);

let load_meta = mode =>
  read(meta_key(mode), slide_meta_of_sexp)
  |> Option.filter(~f=valid_roster(mode));

let save_agent = (mode, name, agent) =>
  write(agent_key(mode, name), Agent.Persistent.sexp_of_t, agent);
let load_agent = (mode, name) =>
  read(agent_key(mode, name), Agent.Persistent.t_of_sexp);

let save_slide_kind = (mode, name, kind) =>
  write(slide_key(mode, name), sexp_of_kind_persistent, kind);

/* The separately saved conversation takes precedence over the one in
   the imported slide. Opening and exporting must see the same one. */
let load_slide_kind = (mode, name) =>
  switch (read(slide_key(mode, name), kind_persistent_of_sexp)) {
  | Some(CodePersist(code)) =>
    let agent = Option.value(load_agent(mode, name), ~default=code.agent);
    Some(
      CodePersist({
        ...code,
        agent,
      }),
    );
  | (Some(DrvPersist(_)) | None) as stored => stored
  };

/* Change-gate for agent saves: serializing a long conversation on
   every editor autosave is the expensive part, so skip when the agent
   model is physically unchanged (edits rebuild the slide record
   but reuse the agent field). */
let last_saved_agent: Hashtbl.t(string, Agent.Model.t) =
  Hashtbl.create(~size=8, (module String));
let last_agent_save_ts: Hashtbl.t(string, float) =
  Hashtbl.create(~size=8, (module String));

let save_slide = (~autosave: bool, mode: mode, sp: Slide.t): unit =>
  switch (sp.dormant, sp.kind) {
  | (true, _) => () /* never write a placeholder over the stored slide */
  | (false, Code({ editor, agent })) =>
    /* The export format has a slot for a conversation. Keep it empty
       here so editing the program never copies a long conversation. */
    save_slide_kind(
      mode,
      sp.name,
      CodePersist({
        editor: Some(CellEditor.Model.persist(editor)),
        agent: Agent.Persistent.persist(Agent.Utils.init()),
      }),
    );
    let agent_key_str = slide_key(mode, sp.name);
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
      save_agent(mode, sp.name, Agent.Persistent.persist(agent));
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
    save_slide_kind(
      mode,
      sp.name,
      DrvPersist(DerivationExerciseMode.Model.persist(model)),
    )
  };

let save_current = (~autosave: bool, mode: mode, model: SlideDeck.t): unit => {
  let names = SlideDeck.names(model);
  save_meta(
    mode,
    {
      current: model.current,
      names,
    },
  );
  save_slide(~autosave, mode, SlideDeck.current(model));
};

let save_left = (mode: mode, ~from: SlideDeck.t, to_: SlideDeck.t): unit => {
  Store.off_screen_unsaved(
    ~from=(from.current, from.slides),
    (to_.current, to_.slides),
  )
  |> List.iter(~f=save_slide(~autosave=false, mode));
  /* Undo can go back to before the slide was first opened: its placeholder
     will be hydrated from the store. */
  let left = SlideDeck.current(from);
  if (List.exists(to_.slides, ~f=sp =>
        sp.dormant && String.equal(sp.name, left.name)
      )) {
    save_slide(~autosave=false, mode, left);
  };
};

let load_slide = (~settings, mode: mode, name: string): Slide.t => {
  let code = (editor, agent) => {
    let editor = CellEditor.Model.unpersist(~settings, editor);
    let agent = Option.map(agent, ~f=Agent.Persistent.unpersist);
    Slide.mk_code(~name, ~editor, ~agent?, ());
  };
  let built_in = agent =>
    switch (Init.find_documentation_drv_spec(name)) {
    | Some(spec) => Slide.mk_drv(~settings, name, spec)
    | None => code(Init.default_documentation_slide_name(name), agent)
    };
  switch (load_slide_kind(mode, name)) {
  | Some(CodePersist({ editor: Some(editor), agent })) =>
    code(editor, Some(agent))
  | Some(CodePersist({ editor: None, agent })) => built_in(Some(agent))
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
  | None => built_in(load_agent(mode, name))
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

/* Serialize all slides into the monolithic export format. */
let export_all =
    (mode: mode, ~default_names: list(string), ~default_current: int): string => {
  let { current, names } = roster(mode, ~default_names, ~default_current);
  let slides =
    List.map(
      names,
      ~f=name => {
        let kind =
          switch (load_slide_kind(mode, name)) {
          | Some(kind) => kind
          | None =>
            let agent =
              Option.value_or_thunk(load_agent(mode, name), ~default=() =>
                Agent.Persistent.persist(Agent.Utils.init())
              );
            CodePersist({
              editor: None,
              agent,
            });
          };
        {
          name,
          kind,
        };
      },
    );
  (current, slides) |> sexp_of_export |> Sexplib.Sexp.to_string;
};

/* Deserialize monolithic export format and distribute to per-slide keys. Every
   slide is written, also one without an editor: the store may hold an edited
   slide of that name, which is not in the imported deck. */
let import_all = (mode: mode, data: string): unit => {
  let unpack = ((current, slides)) => {
    let names = List.map(~f=(sp: exported_slide) => sp.name, slides);
    (
      {
        current,
        names,
      },
      slides,
    );
  };
  switch (Option.map(Store.decode(export_of_sexp, data), ~f=unpack)) {
  | Some((meta, slides)) when valid_roster(mode, meta) =>
    save_meta(mode, meta);
    List.iter(
      ~f=
        ({ name, kind }) => {
          save_slide_kind(mode, name, kind);
          switch (kind) {
          | CodePersist({ agent, _ }) => save_agent(mode, name, agent)
          | DrvPersist(_) => ()
          };
        },
      slides,
    );
  | Some(_)
  | None => print_endline("SlideStore.import_all: error")
  };
};
