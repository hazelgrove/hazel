open Haz3lcore;
open Util;
open Poly;

/* This file follows conventions in [docs/ui-architecture.md] */

module Scratchpad = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type code = {
    stack: CellStack.t,
    editor: CellEditor.Model.t,
    agent: Agent.Model.t,
    outline:
      [@opaque] [@sexp.opaque] [@yojson.opaque] Lazy.t(OutlineControl.t),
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
    | Code({ editor, agent, _ }) =>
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

  let new_code = (~folded=[], ~zoom=?, ~cells=[], editor, agent) =>
    Code({
      stack: CellStack.restore(~zoom?, cells),
      editor,
      agent,
      outline: lazy(OutlineControl.create(~folded, ())),
    });

  let mk_code = (~name, ~editor, ()): t => {
    name,
    kind: new_code(editor, Agent.Utils.init()),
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
        | (Code(code), Some(chat)) => {
            ...s,
            kind:
              Code({
                ...code,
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

  let for_history = (~cell, ~derivation, model: t): t => {
    ...model,
    scratchpads:
      List.map(model.scratchpads, ~f=(s: Scratchpad.t) =>
        switch (s.kind) {
        | Code(code) => {
            ...s,
            kind:
              Code({
                ...code,
                editor: cell(code.editor),
                /* Each pane points back to the whole definition walk.
                   Refresh rebuilds the copies from the open ids. */
                stack:
                  CellStack.restore(~zoom=?code.stack.zoom, code.stack.ids),
                agent: Lazy.force(no_chats),
              }),
          }
        | Drv(d) => {
            ...s,
            kind: Drv(derivation(d)),
          }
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
     <prefix>:<name>:agent  → Agent.Persistent.t
     outline:<prefix>:<name> → ids of folded rows
     cells:<prefix>:<name>  → ids of open cells
     zoom:<prefix>:<name>   → id of the zoomed module's brace, if any */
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

  /* Keep the view preference out of exports and independent of the
     format used to save programs. A slide saved here keeps its tile ids. */
  [@deriving sexp]
  type ids = list(Id.t);
  let fold_key = (prefix, name) => "outline:" ++ slide_key(prefix, name);
  let zoom_key = (prefix, name) => "zoom:" ++ slide_key(prefix, name);
  let cells_key = (prefix, name) => "cells:" ++ slide_key(prefix, name);
  let save_ids = (key, ids) =>
    if (!List.is_empty(ids) || Option.is_some(HazelDB.kv_get(key))) {
      HazelDB.kv_save(key, sexp_of_ids(ids) |> Sexplib.Sexp.to_string);
    };
  let load_ids = key =>
    switch (HazelDB.kv_get(key)) {
    | None => []
    | Some(s) =>
      try(ids_of_sexp(Sexplib.Sexp.of_string(s))) {
      /* Ignore stale view preferences after a format change. */
      | _ => []
      }
    };

  /* Whether a slide newly called `name` would write over nothing of the slides
     `names`. Distinct names are not enough: "_meta" is the roster's key, and
     "A:agent" that of A's conversation. No new name ends ":agent", with a
     slide "A" or without one: undo can bring "A" back, and its conversation,
     unchanged, would not be written again. Every new name is to pass this. */
  let keys_are_free =
      (prefix: string, ~names: list(string), name: string): bool => {
    let keys = name => [slide_key(prefix, name), agent_key(prefix, name)];
    let used = [meta_key(prefix), ...List.concat_map(names, ~f=keys)];
    !String.is_suffix(name, ~suffix=":agent")
    && !List.exists(keys(name), ~f=List.mem(used, ~equal=String.equal));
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
    switch (HazelDB.kv_get(slide_key(prefix, name))) {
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

  let save_slide = (~autosave: bool, prefix: string, sp: Scratchpad.t): unit =>
    switch (sp.dormant, sp.kind) {
    | (true, _) => () /* never write a placeholder over the stored slide */
    | (false, Code({ editor, agent, outline, stack })) =>
      save_ids(cells_key(prefix, sp.name), stack.ids);
      save_ids(zoom_key(prefix, sp.name), Option.to_list(stack.zoom));
      /* Also when the outline is hidden, since the slide may have a new name. */
      let folds = OutlineControl.folded(Lazy.force(outline));
      save_ids(fold_key(prefix, sp.name), folds);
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

  let save_left = (prefix: string, ~from: Model.t, to_: Model.t): unit => {
    Store.off_screen_unsaved(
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

  let load_scratchpad =
      (~settings, prefix: string, name: string): Scratchpad.t => {
    switch (load_slide_kind(prefix, name)) {
    | Some(CodePersist({ editor: e, agent })) =>
      let agent = Option.value(load_agent(prefix, name), ~default=agent);
      let editor =
        (
          switch (e) {
          | Some(e) => e
          | None => Init.default_documentation_slide_name(name)
          }
        )
        |> CellEditor.Model.unpersist(~settings);
      Scratchpad.{
        name,
        kind:
          new_code(
            ~folded=load_ids(fold_key(prefix, name)),
            ~zoom=?List.hd(load_ids(zoom_key(prefix, name))),
            ~cells=load_ids(cells_key(prefix, name)),
            editor,
            Agent.Persistent.unpersist(agent),
          ),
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
        let editor =
          Init.default_documentation_slide_name(name)
          |> CellEditor.Model.unpersist(~settings);
        Scratchpad.{
          name,
          kind: new_code(editor, agent),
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

  /* `restored`, a state from the undo history, with the assistant and the open
     definitions of each slide as they are now: in `live`, the page's slides of
     this mode if it shows them. Otherwise the assistant is in storage. A slide
     that has another name in `live` is found by its place; the slides of a mode
     that is not shown keep their names. */
  let with_present_chats =
      (prefix: string, ~live: option(Model.t), restored: Model.t): Model.t => {
    let names = Model.scratchpad_names(restored);
    let present_names =
      Option.value_map(live, ~default=names, ~f=Model.scratchpad_names);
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
    let slide = (i: int, s: Scratchpad.t): Scratchpad.t =>
      switch (s.dormant, s.kind) {
      | (true, Code(_) | Drv(_))
      | (false, Drv(_)) => s
      | (false, Code({ editor, _ } as code)) =>
        let name = present_name(i, s.name);
        let loaded =
          Option.bind(live, ~f=(live: Model.t) =>
            List.find(live.scratchpads, ~f=(l: Scratchpad.t) =>
              !l.dormant && String.equal(l.name, name)
            )
          );
        let with_view = (stack, agent, outline): Scratchpad.t => {
          let (stack, editor) = CellStack.keep_view(stack, editor);
          {
            ...s,
            kind:
              Code({
                stack,
                editor,
                agent,
                outline,
              }),
          };
        };

        switch (loaded) {
        | Some({ kind: Code(l), _ } as slide) =>
          /* The page's own slide if it is the same, so that save_left finds it
             unchanged */
          phys_equal(l.editor, editor) && String.equal(slide.name, s.name)
            ? slide : with_view(l.stack, l.agent, l.outline)
        | Some({ kind: Drv(_), _ })
        | None =>
          with_view(
            code.stack,
            switch (load_agent(prefix, name)) {
            | Some(p) => Agent.Persistent.unpersist(p)
            | None => Agent.Utils.init()
            },
            code.outline,
          )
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
          (sp: Scratchpad.persistent) => {
            /* Those that were open are of the slide that this replaces. */
            save_ids(cells_key(prefix, sp.name), []);
            save_ids(zoom_key(prefix, sp.name), []);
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
            };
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
  let names = Model.scratchpad_names(model);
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
    | None when Persist.keys_are_free("scratch", ~names, candidate) => {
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
    | Stack(CellStack.action)
    | RefreshStatics
    | AgentAction(Agent.Update.Action.t)
    | DrvAction(DerivationExerciseMode.Update.t)
    | SwitchSlide(int)
    | FoldOutline(Util.Id.t)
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

  let key_prefix = (~is_documentation) =>
    is_documentation ? "doc" : "scratch";

  let rec prompt_slide_name =
          (
            ~error: option(string)=?,
            ~is_free: string => bool,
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

    switch (new_name) {
    | Some(name) when !is_free(name) =>
      prompt_slide_name(
        ~error="Slide name not available. Please choose a different name.",
        ~is_free,
        name,
      )
    | Some(_)
    | None => new_name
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
    let is_free =
      Persist.keys_are_free(
        key_prefix(~is_documentation),
        ~names=Model.scratchpad_names(model),
      );
    switch (is_documentation) {
    | false =>
      let prefix =
        switch (kind) {
        | NewCode => "Scratchpad"
        | NewDrv => "Derivation"
        };
      /* find_exn cannot fail: there is a candidate for every positive int. */
      Sequence.unfold(~init=1, ~f=i =>
        Some((prefix ++ " " ++ string_of_int(i), i + 1))
      )
      |> Sequence.find_exn(~f=is_free)
      |> add_empty_slide;
    | true =>
      switch (prompt_slide_name(~is_free, "New Slide Name")) {
      | None => model // Prompt cancelled so no new scratchpad created
      | Some(name) => add_empty_slide(name)
      }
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
    let on_code = (apply: Scratchpad.code => Updated.t(Scratchpad.code)) => {
      let scratchpad = List.nth_exn(model.scratchpads, model.current);
      switch (scratchpad.kind) {
      | Code(code) =>
        let* code = apply(code);
        {
          ...model,
          scratchpads:
            ListUtil.put_nth(
              model.current,
              {
                ...scratchpad,
                kind: Code(code),
              },
              model.scratchpads,
            ),
        };
      | Drv(_) => model |> return_quiet
      };
    };
    switch (action) {
    | AgentAction(a) =>
      on_code(code => {
        let schedule_agent = (a: Agent.Update.Action.t) =>
          schedule_action(AgentAction(a));
        let (agent, editor) =
          Agent.Update.update(
            a,
            code.agent,
            code.editor,
            settings,
            schedule_agent,
          );
        let edited = editor.is_edit;
        let* editor = editor;
        /* Its edits need not be where the user is looking. */
        let (stack, editor) =
          edited
            ? CellStack.keep_view(~rows=true, code.stack, editor)
            : (code.stack, CellStack.keep_zoom(code.stack, editor));
        {
          ...code,
          agent,
          stack,
          editor,
        };
      })
    | CellAction(a) =>
      on_code(code => {
        let a =
          switch (a) {
          | ResultAction(Answer(id, inner))
              when SlideCheck.accepts(id, code.editor.editor.view_id) =>
            CellEditor.Update.ResultAction(inner)
          /* Other actions do not wrap a worker answer for a view id. */
          | _ => a
          };
        let* editor =
          CellEditor.Update.update(~settings, ~mode=Editable, a, code.editor);
        let (stack, editor) =
          switch (a) {
          | MainEditor(Perform(EditEntries(_))) =>
            CellStack.keep_view(~rows=true, code.stack, editor)
          /* A resize is quiet. The worker won't refresh the copies. */
          | DrawerRows(_) => (CellStack.refresh(code.stack, editor), editor)
          | MainEditor(_)
          | ResultAction(_) => (code.stack, editor)
          };
        {
          ...code,
          stack,
          editor,
        };
      })
    | Stack(a) =>
      on_code(code => {
        let* (stack, editor) =
          CellStack.update(~settings, a, code.stack, code.editor);
        {
          ...code,
          stack,
          editor,
        };
      })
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
    | FoldOutline(id) =>
      switch (List.nth_exn(model.scratchpads, model.current).kind) {
      | Code({ outline, _ }) =>
        OutlineControl.toggle(Lazy.force(outline), id);
        /* Autosave this slide without checking it or taking an undo step. */
        model |> Updated.return_quiet(~is_edit=true);
      | Drv(_) => model |> return_quiet
      }
    | RefreshStatics =>
      CodeWithStatics.StaticsDebounce.force_on_next :=
        !Poly.equal(WorkerClient.slide_mode^, Slides);
      model |> Updated.return_quiet(~recalculate=true);
    | SwitchSlide(i) =>
      WorkerClient.cancel();
      let scratchpads =
        switch (List.nth(model.scratchpads, model.current)) {
        | Some({ kind: Code(code), _ } as sp)
            when Option.is_some(code.editor.editor.rename) =>
          ListUtil.put_nth(
            model.current,
            {
              ...sp,
              kind:
                Code({
                  ...code,
                  editor: {
                    ...code.editor,
                    editor: {
                      ...code.editor.editor,
                      rename: None,
                    },
                  },
                }),
            },
            model.scratchpads,
          )
        | Some(_)
        | None => model.scratchpads
        };
      let* current = i |> Updated.return(~historic=false);
      Persist.hydrate_current(
        ~settings=settings.core,
        key_prefix(~is_documentation),
        {
          scratchpads,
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
          /* The prompt offers the current name, to be kept as it is. */
          ~is_free=
            name =>
              String.equal(name, current.name)
              || Persist.keys_are_free(
                   key_prefix(~is_documentation),
                   ~names=Model.scratchpad_names(model),
                   name,
                 ),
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
                key_prefix(~is_documentation),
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
      | Code(code) =>
        let source =
          switch (is_documentation) {
          | false =>
            CellEditor.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp))
            |> CellEditor.Model.persist
          | true => Init.default_documentation_slide_name(scratchpad.name)
          };
        let* data =
          source
          |> CellEditor.Model.unpersist(~settings=settings.core)
          |> Updated.return;
        {
          ...model,
          scratchpads:
            ListUtil.put_nth(
              model.current,
              {
                ...scratchpad,
                /* Undo shares the outline with this state. Folds of the old
                   rows wait there for it, and are not saved meanwhile. */
                kind:
                  Code({
                    ...code,
                    editor: data,
                    stack: CellStack.restore([]),
                  }),
              },
              model.scratchpads,
            ),
        };
      | Drv(_) =>
        WorkerClient.cancel();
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
        | Code(code) =>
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
                    ...code,
                    editor: new_data,
                    stack: CellStack.restore([]),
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
        ~starting=false,
        ~show_incremental_deco=false,
        ~settings,
        ~autoprobe_mode,
        ~tail_probe=false,
        ~schedule_action,
        ~is_edited,
        model: Model.t,
      )
      : Model.t => {
    let scratchpad = List.nth_exn(model.scratchpads, model.current);
    switch (scratchpad.kind) {
    | Code({ editor, _ } as code) =>
      /* Consumed per-kind: Drv slides delegate to
         DerivationExerciseMode.Update.calculate, which consumes the shared
         debounce itself; consuming it here too would swallow force_on_next
         before RefreshStatics reaches the derivation. */
      let requests = EvalRequest.mk();
      let remote =
        Poly.equal(WorkerClient.slide_mode^, Slides)
        && settings.Language.CoreSettings.statics
        && (
          switch (editor.result.display) {
          | Evaluation(_) => true
          | Stepper(_) => false
          }
        );
      let (statics_mode, (editor, queue)) =
        remote
          ? (
            StaticsMode.Remote,
            /* The pre-mount layout has a no-op dispatcher. Start is the
               first calculation that can actually deliver an answer. */
            starting
              ? (editor, Fn.id)
              : SlideCheck.prepare(
                  ~is_edited,
                  ~refresh=() => schedule_action(RefreshStatics),
                  ~autoprobe_mode,
                  ~settings,
                  ~show_incremental_deco,
                  ~requests,
                  editor,
                ),
          )
          : (
            /* A stepper or a failed worker needs a full local walk even
               when the slide was already up to date. */
            /* With no worker, check edits immediately. Tab can arrive
               before the first provisional offer has any context. */
            Poly.equal(WorkerClient.slide_mode^, Unavailable)
            && (starting || is_edited)
            || Option.is_some(editor.editor.statics.relations)
            || Haz3lcore.CachedStatics.outdated(editor.editor.statics)
            && Option.is_none(editor.editor.statics.catch_up)
              ? StaticsMode.Force
              : CodeWithStatics.StaticsDebounce.consume(
                  ~is_edited, ~schedule_refresh=() =>
                  schedule_action(RefreshStatics)
                ),
            (editor, Fn.id),
          );
      let new_ed =
        CellEditor.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~tail_probe,
          ~drawers=true,
          ~is_edited,
          ~statics_mode,
          ~queue_worker=Some(EvalRequest.queue(requests, "")),
          ~stitch=Fn.id,
          editor,
        );
      let new_ed = queue(new_ed);
      SlideCheck.resume(new_ed.editor);
      if (remote
          && !starting
          && SlideCheck.needs_refresh(editor.editor.editor, new_ed.editor)) {
        schedule_action(RefreshStatics);
      };
      let dispatch = (_key, action) => {
        let send = () => schedule_action(CellAction(ResultAction(action)));
        remote
          ? SlideCheck.result(new_ed.editor.statics.requested, send) : send();
      };
      EvalRequest.send(
        ~schedule=?remote ? Some(SlideCheck.post) : None,
        ~checked=
          SlideCheck.deliver(~refresh=() => schedule_action(RefreshStatics)),
        requests,
        ~pos_of_key=Fn.id,
        ~dispatch,
      );
      let new_sp =
        ListUtil.put_nth(
          model.current,
          {
            ...scratchpad,
            kind:
              Code({
                ...code,
                stack: CellStack.refresh(code.stack, new_ed),
                editor: new_ed,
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
    /* A switch or a run can remove the selected drawer. */
    | Cell(Result(ProbeSteps(span, _))) =>
      switch (List.nth_exn(model.scratchpads, model.current).kind) {
      | Code({ editor: { result: { probe_steps: Some(ps), _ }, _ }, _ })
          when Language.Sample.equal_span_ref(ps.span, span) => selection
      | _ => Cell(MainEditor)
      }
    | Cell(Result(Theorems((id, _)))) =>
      switch (List.nth_exn(model.scratchpads, model.current).kind) {
      | Code({ editor, _ })
          when
            List.mem(
              Util.Calc.get_saved([], editor.result.theorems.thms),
              id,
              ~equal=Util.Id.equal,
            ) => selection
      | _ => Cell(MainEditor)
      }
    | Cell(_)
    | TextBox => selection
    };

  let get_cursor_info =
      (
        ~settings: Settings.t,
        ~inject: Update.t => Ui_effect.t(unit),
        ~selection,
        model: Model.t,
      )
      : cursor(Update.t) => {
    let scratchpad = List.nth_exn(model.scratchpads, model.current);
    let cursor =
      switch (selection, scratchpad.kind) {
      | (Cell(selection), Code({ editor, _ })) =>
        let wrap = (a: CellEditor.Update.t): Update.t =>
          switch (a) {
          | MainEditor(a) => Stack(Here(a))
          | ResultAction(_)
          | DrawerRows(_) => CellAction(a)
          };
        let+ a =
          CellEditor.Selection.get_cursor_info(
            ~inject=a => inject(wrap(a)),
            ~selection,
            ~mode=Editable,
            editor,
          );
        wrap(a);
      | (Drv(selection), Drv(m)) =>
        let+ a =
          DerivationExerciseMode.Selection.get_cursor_info(
            ~settings,
            ~scratch_mode=true,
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
        ~globals: Globals.t,
        ~signal: event => 'a,
        ~inject: Update.t => 'a,
        ~inject_explainthis,
        ~selected: option(Selection.t),
        model: Model.t,
      ) => {
    let current = List.nth_exn(model.scratchpads, model.current);
    switch (current.kind) {
    | Code({ editor, stack, _ }) =>
      (SlideContent.get_content(current.name) |> Option.to_list)
      @ {
        let selected =
          switch (selected) {
          | Some(Selection.Cell(s)) => Some(s)
          | Some(Drv(_) | TextBox)
          | None => None
          };
        CellStack.View.view(
          ~stack_action=a => inject(Update.Stack(a)),
          ~inject=a => inject(Update.CellAction(a)),
          ~selected,
          ~dynamics=globals.settings.core.dynamics,
          ~draw=
            (~inject, ~escape, ~selected, ~cull, ~status, editor) =>
              CellEditor.View.view(
                ~escape?,
                ~cull,
                ~globals,
                ~signal=
                  fun
                  | MakeActive(selection) =>
                    signal(MakeActive(Cell(selection))),
                ~inject,
                ~selected,
                ~mode=Editable,
                ~lines=true,
                ~result_kind=status ? `StatusLine : `NoResults,
                editor,
              ),
          stack,
          editor,
        );
      }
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
