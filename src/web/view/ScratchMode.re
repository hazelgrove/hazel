open Haz3lcore;
open Util;
open Poly;

/* This file follows conventions in [docs/ui-architecture.md] */

module Scratchpad = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type code = {
    editor: CellEditor.Model.t,
    agent: Agent.Model.t,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type kind =
    | Code(code)
    | Drv(DerivationExerciseMode.Model.t);

  /* Lazy hydration: boot builds a full editor (parse + statics cache +
     agent state) for the CURRENT slide only; every other slide is a
     blank placeholder with [dormant] set, swapped for the real slide on
     first switch (Persist.hydrate_current). Persist.save_slide refuses
     to write a dormant placeholder over the stored slide. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    name: string,
    kind,
    dormant: bool,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type code_persistent = {
    editor: option(CellEditor.Model.persistent),
    agent: Agent.Persistent.t,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type kind_persistent =
    | CodePersist(code_persistent)
    | DrvPersist(DerivationExerciseMode.Model.persistent);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    name: string,
    kind: kind_persistent,
  };

  let persist = (s: t): persistent => {
    switch (s.kind) {
    | Code({ editor, agent }) =>
      let current_zipper = editor.editor.editor.state.zipper;
      let current_segment = Zipper.zip(current_zipper);
      let original = Init.find_documentation_slide(s.name);
      /* Originals are text-backed (committed .hz) and mint fresh ids on
         every parse, so id-sensitive segment equality can never match;
         compare by the text projection instead — FastParse loads the
         text verbatim, so an unedited slide prints byte-identically
         modulo the stored final newline (the writer's artifact, which
         the print never carries). */
      let unchanged =
        switch (original) {
        | None => false
        | Some(pce) =>
          String.equal(
            MarkerParse.seg_to_text(
              ~refractors=current_zipper.refractors.manuals,
              current_segment,
            ),
            Util.StringUtil.strip_final_newline(
              pce.editor.zipper.backup_text,
            ),
          )
        };
      let editor_persist =
        if (unchanged) {
          None;
        } else {
          Some(CellEditor.Model.persist(editor));
        };
      {
        name: s.name,
        kind:
          CodePersist({
            editor: editor_persist,
            agent: Agent.Persistent.persist(agent),
          }),
      };
    | Drv(m) => {
        name: s.name,
        kind: DrvPersist(DerivationExerciseMode.Model.persist(m)),
      }
    };
  };

  let mk_code = (~name, ~editor, ()): t => {
    name,
    kind:
      Code({
        editor,
        agent: Agent.Utils.init(),
      }),
    dormant: false,
  };

  let blank_code = (name: string): t =>
    mk_code(
      ~name,
      ~editor=CellEditor.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp)),
      (),
    );

  let dormant_code = (name: string): t => {
    ...blank_code(name),
    dormant: true,
  };

  let mk_drv = (~settings, name: string, spec: DerivationExercise.spec): t => {
    name,
    kind:
      Drv(
        DerivationExerciseMode.Model.of_spec(
          ~settings,
          ~instructor_mode=false,
          spec,
        ),
      ),
    dormant: false,
  };

  let blank_drv = (~settings, name: string): t =>
    mk_drv(
      ~settings,
      name,
      DerivationExercise.blank_spec(~title=name, ~module_name=name),
    );
};

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    current: int,
    scratchpads: list(Scratchpad.t),
  };

  /* The monolithic export/import format (per-slide keys are the live
     storage; see Persist below). */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = (int, list(Scratchpad.persistent));

  let scratchpad_names = (model: t): list(string) =>
    List.map(~f=(s: Scratchpad.t) => s.name, model.scratchpads);

  /* The loaded slides of `from` that `model` no longer has, with their chats.
     A slide is known by its chats, as a new one may take its name. */
  let gone_chats = (~from: t, model: t): list((string, Agent.Persistent.t)) => {
    let has_chat_of = (agent: Agent.Model.t, s: Scratchpad.t) =>
      switch (s.kind) {
      | Code(c) =>
        phys_equal(c.agent, agent)
        || Id.Map.existsi(agent.chat_system.chat_map, ~f=(~key, ~data as _) =>
             Id.Map.mem(c.agent.chat_system.chat_map, key)
           )
      | Drv(_) => false
      };
    List.filter_map(from.scratchpads, ~f=(s: Scratchpad.t) =>
      switch (s.dormant, s.kind) {
      | (false, Code({ agent, _ }))
          when !List.exists(model.scratchpads, ~f=has_chat_of(agent)) =>
        Some((s.name, Agent.Persistent.persist(agent)))
      | (false, Code(_) | Drv(_))
      | (true, Code(_) | Drv(_)) => None
      }
    );
  };

  /* `model` with these chats, on the slides of these names. */
  let with_chats = (chats: list((string, Agent.Persistent.t)), model: t): t => {
    ...model,
    scratchpads:
      List.map(model.scratchpads, ~f=(s: Scratchpad.t) =>
        switch (s.kind, List.Assoc.find(chats, s.name, ~equal=String.equal)) {
        | (Code({ editor, agent: _ }), Some(chat)) => {
            ...s,
            kind:
              Code({
                editor,
                agent: Agent.Persistent.unpersist(chat),
              }),
          }
        | (Code(_), None)
        | (Drv(_), _) => s
        }
      ),
  };

  /* The assistant has no undo steps of its own, so an undo entry holds none of
     its state: each slide carries this one instead, until
     Persist.with_present_chats gives the slide its own. */
  let no_chats: Lazy.t(Agent.Model.t) = lazy(Agent.Utils.init());

  let without_chats = (model: t): t => {
    ...model,
    scratchpads:
      List.map(model.scratchpads, ~f=(s: Scratchpad.t) =>
        switch (s.kind) {
        | Code({ editor, agent: _ }) => {
            ...s,
            kind:
              Code({
                editor,
                agent: Lazy.force(no_chats),
              }),
          }
        | Drv(_) => s
        }
      ),
  };
};

/* Per-slide IndexedDB persistence. Each scratchpad's editor and agent
   data is stored as separate HazelDB KV keys, so autosave only writes
   the current slide.

   Key layout:
     <prefix>:_meta         → slide_meta (current_index, names)
     <prefix>:<name>        → CellEditor.Model.persistent
     <prefix>:<name>:agent  → Agent.Persistent.t */
module Persist = {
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

  /* Whether a new slide called `name` would write over nothing of the slides
     `names`. Distinct names are not enough: "_meta" is the roster's key, and
     "A:agent" that of A's conversation. */
  let keys_are_free =
      (prefix: string, ~names: list(string), name: string): bool => {
    let keys = name => [slide_key(prefix, name), agent_key(prefix, name)];
    let used = [meta_key(prefix), ...List.concat_map(names, ~f=keys)];
    !List.exists(keys(name), ~f=List.mem(used, ~equal=String.equal));
  };
  let is_agent_key = (key: string): bool =>
    String.is_suffix(key, ~suffix=":agent");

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
      (prefix: string, name: string, kind: Scratchpad.kind_persistent): unit => {
    let key = slide_key(prefix, name);
    let serialized =
      kind |> Scratchpad.sexp_of_kind_persistent |> Sexplib.Sexp.to_string;
    HazelDB.kv_save(key, serialized);
  };

  /* Load a slide blob. Tries the new schema first; on parse failure,
     falls back to legacy CellEditor-only blobs and wraps them as a Code kind. */
  let load_slide_kind =
      (prefix: string, name: string): option(Scratchpad.kind_persistent) =>
    /* Earlier versions kept the chats, which may show an API key, in here */
    switch (
      Option.bind(HazelDB.kv_get(slide_key(prefix, name)), ~f=Keyless.clean)
    ) {
    | None => None
    | Some(data) =>
      let sexp = Sexplib.Sexp.of_string(data);
      switch (Scratchpad.kind_persistent_of_sexp(sexp)) {
      | k => Some(k)
      | exception _ =>
        switch (CellEditor.Model.persistent_of_sexp(sexp)) {
        | e =>
          Some(
            Scratchpad.CodePersist({
              editor: Some(e),
              agent: Agent.Persistent.persist(Agent.Utils.init()),
            }),
          )
        | exception _ => None
        }
      };
    };

  /* Change-gate for agent saves: serializing a long conversation on
     every editor autosave is the expensive part, so skip when the agent
     model is physically unchanged (edits rebuild the scratchpad record
     but reuse the agent field). */
  let last_saved_agent: Hashtbl.t(string, Agent.Model.t) =
    Hashtbl.create(~size=8, (module String));

  let save_agent =
      (prefix: string, name: string, agent: Agent.Persistent.t): unit => {
    let key = agent_key(prefix, name);
    let serialized =
      agent |> Agent.Persistent.sexp_of_t |> Sexplib.Sexp.to_string;
    HazelDB.kv_save(key, serialized);
    /* `save_slide` sets this again; an import must not leave the
       conversation it replaced looking saved */
    Hashtbl.remove(last_saved_agent, slide_key(prefix, name));
  };

  let load_agent = (prefix: string, name: string): option(Agent.Persistent.t) =>
    switch (
      Option.bind(HazelDB.kv_get(agent_key(prefix, name)), ~f=Keyless.clean)
    ) {
    | Some(data) =>
      try(Some(data |> Sexplib.Sexp.of_string |> Agent.Persistent.t_of_sexp)) {
      | _ => None
      }
    | None => None
    };

  let last_agent_save_ts: Hashtbl.t(string, float) =
    Hashtbl.create(~size=8, (module String));

  /* `may_wait` allows a busy agent's save to be put off, as a later autosave
     will make it. */
  let save_agent_if_changed =
      (prefix: string, name: string, agent: Agent.Model.t, ~may_wait: bool)
      : unit => {
    let agent_key_str = slide_key(prefix, name);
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
      may_wait
      && (
        Option.is_some(agent.awaiting_response)
        || Option.is_some(agent.pending_dispatch_send)
      );
    let now = JsUtil.timestamp();
    let recently =
      Option.exists(Hashtbl.find(last_agent_save_ts, agent_key_str), ~f=t =>
        Float.(now -. t < 10000.)
      );
    if (!unchanged && !(busy && recently)) {
      save_agent(prefix, name, Agent.Persistent.persist(agent));
      /* A journaled save is not in the store: the page may only have been
         hidden, and what it holds then still has to be saved. */
      if (! HazelDB.journaling^) {
        Hashtbl.set(last_saved_agent, ~key=agent_key_str, ~data=agent);
        Hashtbl.set(last_agent_save_ts, ~key=agent_key_str, ~data=now);
      };
    };
  };

  let save_slide = (~autosave: bool, prefix: string, sp: Scratchpad.t): unit =>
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
      save_agent_if_changed(prefix, sp.name, agent, ~may_wait=autosave);
    | (false, Drv(_)) =>
      switch (Scratchpad.persist(sp).kind) {
      | DrvPersist(_) as k => save_slide_kind(prefix, sp.name, k)
      | CodePersist(_) => ()
      }
    };

  let save_current = (~autosave: bool, prefix: string, model: Model.t): unit => {
    let names = Model.scratchpad_names(model);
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
      List.nth_exn(model.scratchpads, model.current),
    );
  };

  /* History gives each slide of an undo entry its chats back, in a new value
     (with_present_chats). */
  let stored_alike = (a: Scratchpad.t, b: Scratchpad.t): bool =>
    phys_equal(a, b)
    || String.equal(a.name, b.name)
    && Bool.equal(a.dormant, b.dormant)
    && (
      switch (a.kind, b.kind) {
      | (Code(a), Code(b)) =>
        phys_equal(a.editor, b.editor)
        && phys_equal(a.agent.chat_system, b.agent.chat_system)
        && phys_equal(a.agent.prompting, b.agent.prompting)
      | (Drv(a), Drv(b)) => phys_equal(a, b)
      | (Code(_), Drv(_))
      | (Drv(_), Code(_)) => false
      }
    );

  let save_left = (prefix: string, ~from: Model.t, to_: Model.t): unit => {
    Store.off_screen_unsaved(
      ~same=stored_alike,
      ~from=(from.current, from.scratchpads),
      (to_.current, to_.scratchpads),
    )
    |> List.iter(~f=save_slide(~autosave=false, prefix));
    /* Undo can go back to before the slide was first opened: its placeholder
       will be hydrated from the store. */
    let left = List.nth_exn(from.scratchpads, from.current);
    if (List.exists(to_.scratchpads, ~f=sp =>
          sp.dormant && String.equal(sp.name, left.name)
        )) {
      save_slide(~autosave=false, prefix, left);
    };
  };

  /* For when a slide has left the screen (History.leave). The page holds the
     only up to date copy of the chats, which undo does not restore, and
     autosave may not have run since they changed; it also saves only the
     current slide. The stored code and slide list are left alone: they may be
     an import's, or hold what an undo has just taken back. */
  let save_chats = (prefix: string, model: Model.t): unit =>
    List.iter(model.scratchpads, ~f=(sp: Scratchpad.t) =>
      switch (sp.dormant, sp.kind) {
      | (false, Code({ agent, _ })) =>
        save_agent_if_changed(prefix, sp.name, agent, ~may_wait=false)
      | (false, Drv(_))
      | (true, Code(_) | Drv(_)) => ()
      }
    );

  let load_scratchpad =
      (~settings, prefix: string, name: string): Scratchpad.t => {
    switch (load_slide_kind(prefix, name)) {
    | Some(CodePersist({ editor: e, agent })) =>
      let agent = Option.value(load_agent(prefix, name), ~default=agent);
      Scratchpad.{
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
      Scratchpad.{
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
      | Some(spec) => Scratchpad.mk_drv(~settings, name, spec)
      | None =>
        let agent =
          switch (load_agent(prefix, name)) {
          | Some(p) => Agent.Persistent.unpersist(p)
          | None => Agent.Utils.init()
          };
        Scratchpad.{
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

  let load_all =
      (
        prefix: string,
        ~settings,
        ~default_names: list(string),
        ~default_current: int,
      )
      : Model.t => {
    let (current, names) =
      switch (load_meta(prefix)) {
      | Some(meta) => (meta.current, meta.names)
      | None => (default_current, default_names)
      };
    Model.{
      current,
      scratchpads:
        List.mapi(
          ~f=
            (i, name) =>
              i == current
                ? load_scratchpad(~settings, prefix, name)
                : Scratchpad.dormant_code(name),
          names,
        ),
    };
  };

  /* Swap the placeholder at [current] for the real slide, if dormant. */
  let hydrate_current = (~settings, prefix: string, model: Model.t): Model.t => {
    let sp = List.nth_exn(model.scratchpads, model.current);
    if (sp.dormant) {
      {
        ...model,
        scratchpads:
          Util.ListUtil.put_nth(
            model.current,
            load_scratchpad(~settings, prefix, sp.name),
            model.scratchpads,
          ),
      };
    } else {
      model;
    };
  };

  /* `restored`, a state from the undo history, with the assistant of each slide
     as it is now: in `live`, the page's slides of this mode if it shows them,
     and otherwise in storage. A slide that now has another name is found by its
     place, unless an import replaced the whole list of slides. */
  let with_present_chats =
      (
        prefix: string,
        ~live: option(Model.t),
        ~full_import: bool,
        restored: Model.t,
      )
      : Model.t => {
    let names = Model.scratchpad_names(restored);
    let present_names =
      switch (live, load_meta(prefix)) {
      | (Some(live), _) => Model.scratchpad_names(live)
      | (None, Some(meta)) => meta.names
      | (None, None) => names
      };
    let present_name = (i: int, name: string): string =>
      switch (List.nth(present_names, i)) {
      | Some(other)
          when
            !full_import
            && List.length(present_names) == List.length(names)
            && !List.mem(present_names, name, ~equal=String.equal)
            && !List.mem(names, other, ~equal=String.equal) => other
      | Some(_)
      | None => name
      };
    let slide = (i: int, s: Scratchpad.t): Scratchpad.t => {
      let name = present_name(i, s.name);
      let loaded =
        Option.bind(live, ~f=(live: Model.t) =>
          List.find(live.scratchpads, ~f=(l: Scratchpad.t) =>
            !l.dormant && String.equal(l.name, name)
          )
        );
      if (s.dormant) {
        switch (loaded) {
        /* a placeholder stands for the slide as it is now, which is loaded;
           an import's placeholder holds imported code in storage instead */
        | Some(l) when !full_import => {
            ...l,
            name: s.name,
          }
        | Some(_)
        | None => s
        };
      } else {
        switch (s.kind) {
        | Drv(_) => s
        | Code({ editor, agent: _ }) =>
          let agent =
            switch (loaded) {
            | Some({ kind: Code({ agent, _ }), _ }) => agent
            | Some({ kind: Drv(_), _ })
            | None =>
              switch (load_agent(prefix, name)) {
              | Some(p) => Agent.Persistent.unpersist(p)
              | None => Agent.Utils.init()
              }
            };
          {
            ...s,
            kind:
              Code({
                editor,
                agent,
              }),
          };
        };
      };
    };
    {
      ...restored,
      scratchpads: List.mapi(restored.scratchpads, ~f=slide),
    };
  };

  /* Serialize all slides into the monolithic export format. */
  let export_all =
      (prefix: string, ~default_names: list(string), ~default_current: int)
      : string => {
    let (current, names) =
      switch (load_meta(prefix)) {
      | Some(meta) => (meta.current, meta.names)
      | None => (default_current, default_names)
      };
    let scratchpads: list(Scratchpad.persistent) =
      List.map(
        ~f=
          name =>
            switch (load_slide_kind(prefix, name)) {
            | Some(CodePersist({ editor, agent })) =>
              let agent =
                Option.value(load_agent(prefix, name), ~default=agent);
              Scratchpad.{
                name,
                kind:
                  CodePersist({
                    editor,
                    agent,
                  }),
              };
            | Some(DrvPersist(_) as k) =>
              Scratchpad.{
                name,
                kind: k,
              }
            | None =>
              let agent =
                switch (load_agent(prefix, name)) {
                | Some(a) => a
                | None => Agent.Persistent.persist(Agent.Utils.init())
                };
              Scratchpad.{
                name,
                kind:
                  CodePersist({
                    editor: None,
                    agent,
                  }),
              };
            },
        names,
      );
    let persistent: Model.persistent = (current, scratchpads);
    persistent |> Model.sexp_of_persistent |> Sexplib.Sexp.to_string;
  };

  /* Deserialize monolithic export format and distribute to per-slide keys. */
  let import_all = (prefix: string, data: string): unit =>
    try({
      let persistent: Model.persistent =
        data |> Sexplib.Sexp.of_string |> Model.persistent_of_sexp;
      let (current, scratchpads) = persistent;
      let names =
        List.map(~f=(sp: Scratchpad.persistent) => sp.name, scratchpads);
      save_meta(
        prefix,
        {
          current,
          names,
        },
      );
      List.iter(
        ~f=
          (sp: Scratchpad.persistent) =>
            switch (sp.kind) {
            | CodePersist({ editor, agent }) =>
              switch (editor) {
              | Some(_) =>
                save_slide_kind(
                  prefix,
                  sp.name,
                  CodePersist({
                    editor,
                    agent,
                  }),
                )
              | None => ()
              };
              save_agent(prefix, sp.name, agent);
            | DrvPersist(_) as k => save_slide_kind(prefix, sp.name, k)
            },
        scratchpads,
      );
    }) {
    | _ => print_endline("ScratchMode.Persist.import_all: error")
    };
};

/* A link never writes over a scratchpad. Its text goes to the first of
   "name", "name (shared)", "name (shared 2)", ... that is free; one of these
   that already holds the text, as after a reload of the link, is opened
   instead. */
let add_shared =
    (
      ~settings: Language.CoreSettings.t,
      ~name: string,
      ~text: string,
      model: Model.t,
    )
    : Model.t => {
  /* zipper: "" = the intentional text path (share links carry only
     text); a non-empty sentinel would take the sexp arm and print the
     stale-serialization warning on every share-link load */
  let editor =
    CellEditor.Model.unpersist(
      ~settings,
      {
        editor: {
          root: Exp,
          zipper: {
            zipper: "",
            backup_text: text,
          },
        },
        result: EvalResult.Model.init |> EvalResult.Model.persist,
      },
    );
  let shared = CellEditor.Model.to_string(editor);
  let holds_shared = (sp: Scratchpad.t) => {
    let sp =
      sp.dormant
        ? Persist.load_scratchpad(~settings, "scratch", sp.name) : sp;
    switch (sp.kind) {
    | Code({ editor, _ }) =>
      String.equal(CellEditor.Model.to_string(editor), shared)
    | Drv(_) => false
    };
  };
  /* A name ending in ":agent" is never new: a slide added later, called what
     comes before it, would keep its conversation under this one's key. */
  let names = Model.scratchpad_names(model);
  let free = candidate =>
    !String.is_suffix(candidate, ~suffix=":agent")
    && Persist.keys_are_free("scratch", ~names, candidate);
  let rec place = (n: int): Model.t => {
    let candidate =
      switch (n) {
      | 0 => name
      | 1 => name ++ " (shared)"
      | n => name ++ " (shared " ++ string_of_int(n) ++ ")"
      };
    switch (
      List.findi(model.scratchpads, ~f=(_, sp) =>
        String.equal(sp.name, candidate)
      )
    ) {
    | None when free(candidate) => {
        current: List.length(model.scratchpads),
        scratchpads:
          model.scratchpads
          @ [Scratchpad.mk_code(~name=candidate, ~editor, ())],
      }
    | Some((current, sp)) when holds_shared(sp) =>
      Persist.hydrate_current(
        ~settings,
        "scratch",
        {
          ...model,
          current,
        },
      )
    | None
    | Some(_) => place(n + 1)
    };
  };
  place(0);
};

let integrate_share =
    (~settings: Language.CoreSettings.t, model: Model.t): Model.t =>
  switch (JsUtil.QueryParams.get_param("share")) {
  | None => model
  | Some(data) =>
    let name =
      JsUtil.QueryParams.get_param("name")
      |> Option.value(~default="Unknown Share");
    add_shared(~settings, ~name, ~text=StringUtil.decompress(data), model);
  };

module Update = {
  open Updated;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | CellAction(CellEditor.Update.t)
    | RefreshStatics
    | AgentAction(Agent.Update.Action.t)
    | DrvAction(DerivationExerciseMode.Update.t)
    | SwitchSlide(int)
    | ResetCurrent
    | InitImportScratchpad([@opaque] Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
    | FinishImportScratchpad(option(string))
    | Export
    | Encode
    | AddSlide
    | AddDrvSlide
    | RenameSlide
    | DeleteSlide;

  let export_scratch_slide = (model: Model.t): unit => {
    let scratchpad = List.nth_exn(model.scratchpads, model.current);
    switch (scratchpad.kind) {
    | Code({ editor, _ }) =>
      let persistent = CellEditor.Model.persist(editor);
      let data =
        persistent
        |> CellEditor.Model.sexp_of_persistent
        |> Sexplib.Sexp.to_string;
      let current_name = scratchpad.name;
      let filename = current_name |> StringUtil.sanitize_filename;
      JsUtil.download_string_file(
        ~filename,
        ~content_type="text/plain",
        ~contents=data,
      );
    | Drv(_) => ()
    };
  };

  /* What Share does to the URL's query params for a slide, in order; `None`
     removes one. A derivation slide has no shareable text, so it removes
     both, lest an earlier slide's link be copied as this one's. */
  let share_params =
      (scratchpad: Scratchpad.t): list((string, option(string))) =>
    switch (scratchpad.kind) {
    | Code({ editor, _ }) => [
        ("name", Some(scratchpad.name)),
        (
          "share",
          Some(editor |> CellEditor.Model.to_string |> StringUtil.compress),
        ),
      ]
    | Drv(_) => [("name", None), ("share", None)]
    };

  let encode_scratch_slide = (model: Model.t): unit =>
    List.nth_exn(model.scratchpads, model.current)
    |> share_params
    |> List.iter(~f=((name, value)) =>
         JsUtil.QueryParams.set_param(name, value)
       );
  let rec prompt_slide_name =
          (
            ~error: option(string)=?,
            ~existing_scratchpads: Sequence.t(string),
            default: string,
          )
          : Option.t(string) => {
    let new_name =
      JsUtil.prompt(
        (
          switch (error) {
          | Some(e) => e ++ "\n"
          | None => ""
          }
        )
        ++ "Enter new slide name:",
        default,
      );

    if (existing_scratchpads
        |> Sequence.exists(~f=name =>
             Option.equal(String.equal, Some(name), new_name)
           )) {
      prompt_slide_name(
        ~error="Slide name already exists. Please choose a different name.",
        ~existing_scratchpads,
        Option.value(~default, new_name),
      );
    } else {
      new_name;
    };
  };

  /* Kind of scratchpad to create. Code is the default ("Scratchpad N");
     Drv creates a blank derivation slide with the same auto-naming scheme. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type new_slide_kind =
    | NewCode
    | NewDrv;

  let add_new_slide =
      (
        ~kind: new_slide_kind,
        ~settings: Language.CoreSettings.t,
        model: Model.t,
        is_documentation: bool,
      )
      : Model.t => {
    let blank = name =>
      switch (kind) {
      | NewCode => Scratchpad.blank_code(name)
      | NewDrv => Scratchpad.blank_drv(~settings, name)
      };
    let add_empty_slide = (name): Model.t => {
      current: List.length(model.scratchpads),
      scratchpads: model.scratchpads @ [blank(name)],
    };
    switch (is_documentation) {
    | false =>
      let prefix =
        switch (kind) {
        | NewCode => "Scratchpad"
        | NewDrv => "Derivation"
        };
      let used_numbers =
        model.scratchpads
        |> List.filter_map(~f=(s: Scratchpad.t) => {
             switch (String.split(s.name, ~on=' ')) {
             | [p, num] when String.equal(p, prefix) =>
               int_of_string_opt(num)
             | _ => None
             }
           });
      /* find_exn cannot fail: the candidates are every positive int. */
      let new_number =
        Sequence.unfold(~init=1, ~f=i => Some((i, i + 1)))
        |> Sequence.find_exn(~f=i =>
             !List.mem(used_numbers, i, ~equal=Int.equal)
           );

      add_empty_slide(prefix ++ " " ++ string_of_int(new_number));
    | true =>
      let new_name =
        prompt_slide_name(
          ~existing_scratchpads=
            model.scratchpads
            |> Sequence.of_list
            |> Sequence.map(~f=(s: Scratchpad.t) => s.name),
          "New Slide Name",
        );
      switch (new_name) {
      | None => model // Prompt cancelled so no new scratchpad created
      | Some(name) => add_empty_slide(name)
      };
    };
  };

  let update =
      (
        ~schedule_action,
        ~settings: Settings.t,
        ~is_documentation: bool,
        action: t,
        model: Model.t,
      ) => {
    switch (action) {
    | AgentAction(a) =>
      let scratchpad = List.nth_exn(model.scratchpads, model.current);
      switch (scratchpad.kind) {
      | Code({ editor, agent }) =>
        let schedule_agent = (a: Agent.Update.Action.t) =>
          schedule_action(AgentAction(a));
        let (new_agent, updated_editor) =
          Agent.Update.update(a, agent, editor, settings, schedule_agent);
        let* new_ed = updated_editor;
        let new_sp =
          ListUtil.put_nth(
            model.current,
            {
              ...scratchpad,
              kind:
                Code({
                  editor: new_ed,
                  agent: new_agent,
                }),
            },
            model.scratchpads,
          );
        {
          ...model,
          scratchpads: new_sp,
        };
      | Drv(_) => model |> return_quiet
      };
    | CellAction(a) =>
      let scratchpad = List.nth_exn(model.scratchpads, model.current);
      switch (scratchpad.kind) {
      | Code({ editor, agent }) =>
        let* new_ed = CellEditor.Update.update(~settings, a, editor);
        let new_sp =
          ListUtil.put_nth(
            model.current,
            {
              ...scratchpad,
              kind:
                Code({
                  editor: new_ed,
                  agent,
                }),
            },
            model.scratchpads,
          );
        let new_model = {
          ...model,
          scratchpads: new_sp,
        };
        new_model;
      | Drv(_) => model |> return_quiet
      };
    | DrvAction(a) =>
      let scratchpad = List.nth_exn(model.scratchpads, model.current);
      switch (scratchpad.kind) {
      | Drv(m) =>
        let* new_m =
          DerivationExerciseMode.Update.update(
            ~settings,
            ~schedule_action=a => schedule_action(DrvAction(a)),
            ~scratch_mode=true,
            a,
            m,
          );
        let new_sp =
          ListUtil.put_nth(
            model.current,
            {
              ...scratchpad,
              kind: Drv(new_m),
            },
            model.scratchpads,
          );
        {
          ...model,
          scratchpads: new_sp,
        };
      | Code(_) => model |> return_quiet
      };
    | RefreshStatics =>
      CodeWithStatics.StaticsDebounce.force_on_next := true;
      model |> Updated.return_quiet(~recalculate=true);
    | SwitchSlide(i) =>
      WorkerClient.cancel();
      let* current = i |> Updated.return(~historic=false);
      Persist.hydrate_current(
        ~settings=settings.core,
        is_documentation ? "doc" : "scratch",
        {
          ...model,
          current,
        },
      );
    | AddSlide =>
      WorkerClient.cancel();
      Updated.return(
        add_new_slide(
          ~kind=NewCode,
          ~settings=settings.core,
          model,
          is_documentation,
        ),
      );
    | AddDrvSlide =>
      WorkerClient.cancel();
      Updated.return(
        add_new_slide(
          ~kind=NewDrv,
          ~settings=settings.core,
          model,
          is_documentation,
        ),
      );
    | RenameSlide =>
      let current = List.nth_exn(model.scratchpads, model.current);
      let new_name =
        prompt_slide_name(
          ~existing_scratchpads=
            model.scratchpads
            |> Sequence.of_list
            |> Sequence.filteri(~f=(idx, _) => idx != model.current)
            |> Sequence.map(~f=(s: Scratchpad.t) => s.name),
          current.name,
        );

      switch (new_name) {
      | None => model |> return_quiet
      | Some(new_name) =>
        let new_sp =
          ListUtil.put_nth(
            model.current,
            {
              ...current,
              name: new_name,
            },
            model.scratchpads,
          );
        Updated.return({
          ...model,
          scratchpads: new_sp,
        });
      };
    | DeleteSlide =>
      let confirmed =
        JsUtil.confirm(
          "Are you SURE you want to delete this slide? You will lose any existing code that you have written, and course staff have no way to restore it!",
        );
      if (confirmed) {
        WorkerClient.cancel();
        let new_sp =
          ListUtil.remove_nth(model.current, model.scratchpads)
          |> Option.value(~default=model.scratchpads);

        let m: Model.t =
          List.is_empty(new_sp)
            ? add_new_slide(
                ~kind=NewCode,
                ~settings=settings.core,
                {
                  ...model,
                  scratchpads: [],
                },
                is_documentation,
              )
            : Persist.hydrate_current(
                ~settings=settings.core,
                is_documentation ? "doc" : "scratch",
                {
                  scratchpads: new_sp,
                  current: max(model.current - 1, 0),
                },
              );
        Updated.return(m);
      } else {
        model |> return_quiet;
      };

    | ResetCurrent =>
      let scratchpad = List.nth_exn(model.scratchpads, model.current);
      switch (scratchpad.kind) {
      | Code({ agent, _ }) =>
        let source =
          switch (is_documentation) {
          | false =>
            CellEditor.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp))
            |> CellEditor.Model.persist
          | true => Init.default_documentation_slide_name(scratchpad.name)
          };
        let* data = source |> CellEditor.Model.unpersist |> Updated.return;
        {
          ...model,
          scratchpads:
            ListUtil.put_nth(
              model.current,
              {
                ...scratchpad,
                kind:
                  Code({
                    editor: data,
                    agent,
                  }),
              },
              model.scratchpads,
            ),
        };
      | Drv(_) =>
        let new_sp =
          switch (
            is_documentation
              ? Init.find_documentation_drv_spec(scratchpad.name) : None
          ) {
          | Some(spec) =>
            Scratchpad.mk_drv(~settings=settings.core, scratchpad.name, spec)
          | None =>
            Scratchpad.blank_drv(~settings=settings.core, scratchpad.name)
          };
        {
          ...model,
          scratchpads:
            ListUtil.put_nth(model.current, new_sp, model.scratchpads),
        }
        |> Updated.return;
      };
    | InitImportScratchpad(file) =>
      JsUtil.read_file(file, data =>
        schedule_action(FinishImportScratchpad(data))
      );
      model |> return_quiet;
    | FinishImportScratchpad(data) =>
      // reset file input so same file can be re-imported if desired
      JsUtil.reset_file_input("import-scratchpad");
      switch (data) {
      | None => model |> return_quiet
      | Some(data) =>
        let scratchpad = List.nth_exn(model.scratchpads, model.current);
        switch (scratchpad.kind) {
        | Code({ agent, _ }) =>
          let new_data =
            data
            |> Sexplib.Sexp.of_string
            |> CellEditor.Model.persistent_of_sexp
            |> CellEditor.Model.unpersist(~settings=settings.core);

          let scratchpads =
            ListUtil.put_nth(
              model.current,
              {
                ...scratchpad,
                kind:
                  Code({
                    editor: new_data,
                    agent,
                  }),
              },
              model.scratchpads,
            );
          {
            ...model,
            scratchpads,
          }
          |> Updated.return;
        | Drv(_) => model |> return_quiet
        };
      };
    | Export =>
      export_scratch_slide(model);
      model |> Updated.return_quiet;
    | Encode =>
      encode_scratch_slide(model);
      model |> Updated.return_quiet;
    };
  };

  let calculate =
      (
        ~settings,
        ~autoprobe_mode,
        ~schedule_action,
        ~is_edited,
        model: Model.t,
      )
      : Model.t => {
    let scratchpad = List.nth_exn(model.scratchpads, model.current);
    switch (scratchpad.kind) {
    | Code({ editor, agent }) =>
      /* Consumed per-kind: Drv slides delegate to
         DerivationExerciseMode.Update.calculate, which consumes the shared
         debounce itself; consuming it here too would swallow force_on_next
         before RefreshStatics reaches the derivation. */
      let statics_mode =
        CodeWithStatics.StaticsDebounce.consume(
          ~is_edited, ~schedule_refresh=() =>
          schedule_action(RefreshStatics)
        );
      let worker_request = ref([]);
      let queue_worker =
        Some(
          (req_value: WorkerServer.Request.value) => {
            worker_request := worker_request^ @ [("", req_value)]
          },
        );
      let new_ed =
        CellEditor.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~is_edited,
          ~statics_mode,
          ~queue_worker,
          ~stitch=Fn.id,
          editor,
        );
      let dispatch = (_key, action) =>
        schedule_action(CellAction(ResultAction(action)));
      EvalRequest.request(
        worker_request^,
        ~pos_of_key=Fn.id,
        ~dispatch,
        ~on_timeout=
          List.iter(~f=((key, _)) =>
            dispatch(key, UpdateResult(ResultFail(Timeout)))
          ),
      );
      let new_sp =
        ListUtil.put_nth(
          model.current,
          {
            ...scratchpad,
            kind:
              Code({
                editor: new_ed,
                agent,
              }),
          },
          model.scratchpads,
        );
      {
        ...model,
        scratchpads: new_sp,
      };
    | Drv(m) =>
      let new_m =
        DerivationExerciseMode.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~is_edited,
          ~schedule_action=a => schedule_action(DrvAction(a)),
          m,
        );
      let new_sp =
        ListUtil.put_nth(
          model.current,
          {
            ...scratchpad,
            kind: Drv(new_m),
          },
          model.scratchpads,
        );
      {
        ...model,
        scratchpads: new_sp,
      };
    };
  };
};

module Selection = {
  open Cursor;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Cell(CellEditor.Selection.t)
    | Drv(DerivationExerciseMode.Selection.t)
    | TextBox;

  let clamp = (~selection: t, model: Model.t): t =>
    switch (selection) {
    | Drv(s) =>
      switch (List.nth_exn(model.scratchpads, model.current).kind) {
      | Drv(m) =>
        Drv(DerivationExerciseMode.Selection.clamp(~selection=s, m))
      | Code(_) => selection
      }
    | Cell(_)
    | TextBox => selection
    };

  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~selection, model: Model.t)
      : cursor(Update.t) => {
    let scratchpad = List.nth_exn(model.scratchpads, model.current);
    let cursor =
      switch (selection, scratchpad.kind) {
      | (Cell(selection), Code({ editor, _ })) =>
        let+ a =
          CellEditor.Selection.get_cursor_info(
            ~inject=a => inject(CellAction(a)),
            ~selection,
            editor,
          );
        Update.CellAction(a);
      | (Drv(selection), Drv(m)) =>
        let+ a =
          DerivationExerciseMode.Selection.get_cursor_info(
            ~inject=a => inject(DrvAction(a)),
            ~selection,
            m,
          );
        Update.DrvAction(a);
      | (Cell(_), Drv(_))
      | (Drv(_), Code(_))
      | (TextBox, _) => empty
      };
    cursor
    |> Cursor.with_actions([
         ContextualAction.of_shortcut(
           ~action=inject(Export),
           ExportCurrentScratchpad,
         ),
         ContextualAction.of_shortcut(
           ~action=inject(Encode),
           EncodeCurrentScratchpadInUrl,
         ),
         ContextualAction.of_shortcut(
           ~action=inject(AddSlide),
           AddNewCodeScratchpad,
         ),
         ContextualAction.of_shortcut(
           ~action=inject(AddDrvSlide),
           AddNewDerivationScratchpad,
         ),
         ContextualAction.of_shortcut(
           ~action=inject(RenameSlide),
           RenameCurrentScratchpad,
         ),
         ContextualAction.of_shortcut(
           ~action=inject(DeleteSlide),
           DeleteCurrentScratchpad,
         ),
       ]);
  };

  let jump_to_tile =
      (~settings, tile, model: Model.t): option((Update.t, t)) => {
    let scratchpad = List.nth_exn(model.scratchpads, model.current);
    switch (scratchpad.kind) {
    | Code({ editor, _ }) =>
      CellEditor.Selection.jump_to_tile(tile, editor)
      |> Option.map(~f=((x, y)) => (Update.CellAction(x), Cell(y)))
    | Drv(m) =>
      DerivationExerciseMode.Selection.jump_to_tile(~settings, tile, m)
      |> Option.map(~f=((x, y)) => (Update.DrvAction(x), Drv(y)))
    };
  };

  let get_derivation_info = (~selection: t, model: Model.t) => {
    let scratchpad = List.nth_exn(model.scratchpads, model.current);
    switch (selection, scratchpad.kind) {
    | (Drv(sel), Drv(m)) =>
      DerivationExerciseMode.Selection.get_derivation_info(~selection=sel, m)
    | _ => None
    };
  };
};

module View = {
  type event =
    | MakeActive(Selection.t);

  let view =
      (
        ~globals,
        ~signal: event => 'a,
        ~inject: Update.t => 'a,
        ~inject_explainthis,
        ~selected: option(Selection.t),
        model: Model.t,
      ) => {
    let current = List.nth_exn(model.scratchpads, model.current);
    switch (current.kind) {
    | Code({ editor, _ }) =>
      (SlideContent.get_content(current.name) |> Option.to_list)
      @ [
        CellEditor.View.view(
          ~globals,
          ~signal=
            fun
            | MakeActive(selection) => signal(MakeActive(Cell(selection))),
          ~inject=a => inject(CellAction(a)),
          ~selected=
            switch (selected) {
            | Some(Selection.Cell(s)) => Some(s)
            | _ => None
            },
          ~locked=false,
          editor,
        ),
      ]
    | Drv(m) =>
      DerivationExerciseMode.View.view(
        ~globals,
        ~signal=
          fun
          | MakeActive(s) => signal(MakeActive(Drv(s))),
        ~inject=a => inject(DrvAction(a)),
        ~inject_explainthis,
        ~selection=
          switch (selected) {
          | Some(Selection.Drv(s)) => Some(s)
          | _ => None
          },
        ~scratch_mode=true,
        m,
      )
    };
  };

  let file_menu = (~globals: Globals.t, ~inject: Update.t => 'a, _: Model.t) => {
    let export_button =
      Widgets.button_named(
        Icons.export,
        _ => inject(Export),
        ~tooltip="Export Scratchpad",
      );

    let export_button_for_init =
      Widgets.button_named(
        Icons.export,
        _ => globals.inject_global(ExportForInit),
        ~tooltip="Export for Init",
      );

    let encode_button =
      Widgets.button_named(
        Icons.export,
        _ => inject(Encode),
        ~tooltip="Encode Scratchpad in URL",
      );

    let import_button =
      Widgets.file_select_button_named(
        "import-scratchpad",
        Icons.import,
        file => {
          switch (file) {
          | None => Virtual_dom.Vdom.Effect.Ignore
          | Some(file) => inject(InitImportScratchpad(file))
          }
        },
        ~accept=[],
        ~tooltip="Import Scratchpad",
      );

    let file_group_scratch =
      NutMenu.item_group(
        "File",
        [export_button, export_button_for_init, encode_button, import_button],
      );

    let reset_button =
      Widgets.button_named(
        Icons.trash,
        _ => {
          let confirmed =
            JsUtil.confirm(
              "Are you SURE you want to reset this scratchpad? You will lose any existing code.",
            );
          if (confirmed) {
            inject(ResetCurrent);
          } else {
            Virtual_dom.Vdom.Effect.Ignore;
          };
        },
        ~tooltip="Reset Editor",
      );

    let reparse =
      Widgets.button_named(
        Icons.backpack,
        _ => inject(CellAction(MainEditor(Perform(Reparse)))),
        ~tooltip="Reparse Editor",
      );

    let reset_hazel =
      Widgets.button_named(
        Icons.bomb,
        _ => {
          let confirmed =
            JsUtil.confirm(
              "Are you SURE you want to reset Hazel to its initial state? You will lose any existing code that you have written, and course staff have no way to restore it!",
            );
          if (confirmed) {
            HazelDB.clear_all();
            Js_of_ocaml.Dom_html.window##.location##reload;
          };
          Virtual_dom.Vdom.Effect.Ignore;
        },
        ~tooltip="Reset Hazel (LOSE ALL DATA)",
      );

    let reset_group_scratch =
      NutMenu.item_group("Reset", [reset_button, reparse, reset_hazel]);

    [file_group_scratch, reset_group_scratch];
  };

  let add_drv_slide_button = (~is_documentation, ~inject: Update.t => 'a) =>
    Widgets.button(
      ~tooltip=
        "Add New Derivation " ++ (is_documentation ? "Slide" : "Scratchpad"),
      Icons.entail,
      _ =>
      inject(Update.AddDrvSlide)
    );

  let top_bar =
      (
        ~globals as _,
        ~is_documentation: bool,
        ~inject: Update.t => 'a,
        model: Model.t,
      ) => {
    let unit_name = is_documentation ? "Slide" : "Scratchpad";
    let add_tooltip =
      is_documentation ? "Add New Slide" : "Add New Code Scratchpad";
    EditorModeView.view(
      ~edit_buttons=true,
      ~extra_edit_buttons=[add_drv_slide_button(~is_documentation, ~inject)],
      ~nav_buttons=false,
      ~unit_name,
      ~add_tooltip,
      ~signal=
        fun
        /* No arrows in these modes (~nav_buttons=false above): slides are
           reached through the breadcrumb dropdowns. */
        | Previous
        | Next => Virtual_dom.Vdom.Effect.Ignore
        | Add => inject(AddSlide)
        | Rename => inject(RenameSlide)
        | Delete => inject(DeleteSlide),
      ~indicator=
        EditorModeView.indicator_select(
          ~signal=i => inject(SwitchSlide(i)),
          model.current,
          List.map(
            ~f=(s: Scratchpad.t) => SlidePath.of_string(s.name),
            model.scratchpads,
          ),
        ),
      (),
    );
  };
};
