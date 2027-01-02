open Haz3lcore;
open Util;
open Poly;

/* This file follows conventions in [docs/ui-architecture.md] */

module Scratchpad = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type code = AgentSlide.t;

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
    /* Session identity survives rename and hydration. */
    id: Id.t,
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

  let mk_code = (~name, ~editor, ()): t => {
    id: Id.mk(),
    name,
    kind: Code(AgentSlide.create(editor)),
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
    id: Id.mk(),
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
  /* The slide's position now, if it still exists. */
  let index_of_id = (id: Id.t, model: t): option(int) =>
    List.findi(model.scratchpads, ~f=(_, s: Scratchpad.t) =>
      Id.equal(s.id, id)
    )
    |> Option.map(~f=fst);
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

  /* Whether a slide newly called `name` would write over nothing of the slides
     `names`. Distinct names are not enough: "_meta" is the roster's key, and
     "A:agent" that of A's conversation. No new name ends ":agent", with a
     slide "A" or without one: undo can bring "A" back, and its conversation,
     unchanged, would not be written again. Every new name is to pass this. */
  let keys_are_free =
      (prefix: string, ~names: list(string), name: string): bool => {
    let keys = name => [
      slide_key(prefix, name),
      AgentPersist.key(prefix, name),
    ];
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
      AgentPersist.save_if_changed(~autosave, prefix, sp.name, agent);
    | (false, Drv(m)) =>
      save_slide_kind(
        prefix,
        sp.name,
        DrvPersist(DerivationExerciseMode.Model.persist(m)),
      )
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
    /* A stream chunk or background eval update rebuilds the slide without
       changing its persisted editor data. Only reuse the stored editor if
       it was off screen under this name and its persisted inputs match. */
    let editor_stored = (sp: Scratchpad.t, editor) =>
      switch (Model.index_of_id(sp.id, from)) {
      | Some(i) when i != from.current =>
        let old = List.nth_exn(from.scratchpads, i);
        !old.dormant
        && String.equal(old.name, sp.name)
        && (
          switch (old.kind) {
          | Code(code) =>
            CellEditor.Model.same_persisted(code.editor, editor)
          | Drv(_) => false
          }
        );
      | Some(_)
      | None => false
      };
    let save = (sp: Scratchpad.t) =>
      switch (sp.kind) {
      | Code({ editor, agent }) when !sp.dormant && editor_stored(sp, editor) =>
        AgentPersist.save_if_changed(~autosave=false, prefix, sp.name, agent)
      | Code(_)
      | Drv(_) => save_slide(~autosave=false, prefix, sp)
      };
    Store.off_screen_unsaved(
      ~from=(from.current, from.scratchpads),
      (to_.current, to_.scratchpads),
    )
    |> List.iter(~f=save);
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
      let agent =
        Option.value(AgentPersist.load(prefix, name), ~default=agent);
      Scratchpad.{
        id: Id.mk(),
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
        id: Id.mk(),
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
          switch (AgentPersist.load(prefix, name)) {
          | Some(p) => Agent.Persistent.unpersist(p)
          | None => Agent.Utils.init()
          };
        Scratchpad.{
          id: Id.mk(),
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
            {
              ...load_scratchpad(~settings, prefix, sp.name),
              id: sp.id,
            },
            model.scratchpads,
          ),
      };
    } else {
      model;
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
                Option.value(
                  AgentPersist.load(prefix, name),
                  ~default=agent,
                );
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
                switch (AgentPersist.load(prefix, name)) {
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
              AgentPersist.save(prefix, sp.name, agent);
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
  /* Share carries editor text. Supply the writer's newline that the
     backup reader removes, even when the editor ends in a newline. */
  let editor =
    PersistentZipper.of_text(text ++ "\n")
    |> CellEditor.Model.from_persistent_zipper(~root=Exp)
    |> CellEditor.Model.unpersist(~settings);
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

let read_share = () =>
  Option.bind(JsUtil.QueryParams.get_param("share"), ~f=data
    /* A link cut short in the middle of an escape cannot be decoded. */
    =>
      Option.try_with(() => StringUtil.decompress(data))
      |> Option.map(~f=text => {
           let name =
             JsUtil.QueryParams.get_param("name")
             |> Option.value(~default="Unknown Share");
           (name, text);
         })
    );

module Update = {
  open Updated;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | CellAction(CellEditor.Update.t)
    | SlideResult(Util.Id.t, EvalResult.Update.t)
    | RefreshStatics
    | AgentAction(Id.t, Agent.Update.Action.t)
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

  let asked_of = (model: Model.t, key: WorkerServer.key): option(int) =>
    List.find_map(model.scratchpads, ~f=(sp: Scratchpad.t) =>
      switch (sp.kind) {
      | Code({ editor, _ })
          when !sp.dormant && String.equal(Id.to_string(sp.id), key) =>
        editor.result.asked
      | Code(_)
      | Drv(_) => None
      }
    );

  let calculate_slide = (~schedule_action, ~asked, id) =>
    EvalRequest.calculate_slide(
      ~key=Id.to_string(id),
      ~asked,
      ~dispatch=a => schedule_action(SlideResult(id, a)),
      ~ana=?None,
    );

  let update =
      (
        ~schedule_action,
        ~settings: Settings.t,
        ~is_documentation: bool,
        action: t,
        model: Model.t,
      ) => {
    /* Code results follow their slides. Derivation results use positions
       within the visible derivation, so drop those on departure. */
    let is_live_code_key = (slides, key) =>
      List.exists(slides, ~f=(sp: Scratchpad.t) =>
        switch (sp.kind) {
        | Code(_) => !sp.dormant && String.equal(key, Id.to_string(sp.id))
        | Drv(_) => false
        }
      );
    let retain_code = slides =>
      WorkerClient.retain(is_live_code_key(slides));
    let abandon_drv = (m: DerivationExerciseMode.Model.t) =>
      ignore(
        DerivationExercise.map_stitched(
          (_, cell: CellEditor.Model.t) => {
            Option.iter(cell.result.asked, ~f=WorkerClient.abandon);
            cell;
          },
          m.cells,
        ),
      );
    let abandon_slide = (sp: Scratchpad.t) =>
      switch (sp.kind) {
      | Code({ editor, _ }) =>
        Option.iter(editor.result.asked, ~f=WorkerClient.abandon)
      | Drv(m) => abandon_drv(m)
      };
    let abandon_current_drv = () =>
      switch (List.nth_exn(model.scratchpads, model.current).kind) {
      | Drv(m) => abandon_drv(m)
      | Code(_) => ()
      };
    let retain_other_code = () => {
      abandon_slide(List.nth_exn(model.scratchpads, model.current));
      retain_code(
        List.filteri(model.scratchpads, ~f=(i, _) => i != model.current),
      );
    };
    let update_code = (i, f) => {
      let sp = List.nth_exn(model.scratchpads, i);
      switch (sp.kind) {
      | Drv(_) => model |> return_quiet
      | Code(code) =>
        let* next = f(code);
        phys_equal(next, code)
          ? model
          : {
            ...model,
            scratchpads:
              ListUtil.put_nth(
                i,
                {
                  ...sp,
                  kind: Code(next),
                },
                model.scratchpads,
              ),
          };
      };
    };
    let background = id =>
      !Id.equal(id, List.nth_exn(model.scratchpads, model.current).id);
    let calculate = id =>
      calculate_slide(
        ~schedule_action,
        ~asked=asked_of(model),
        id,
        ~statics_mode=StaticsMode.Normal,
      );
    let on_slide = (id, f) =>
      switch (Model.index_of_id(id, model)) {
      | None => model |> return_quiet
      | Some(i) when List.nth_exn(model.scratchpads, i).dormant =>
        model |> return_quiet
      | Some(i) => update_code(i, f)
      };
    let update_cell = (a, code: Scratchpad.code) => {
      let* editor = CellEditor.Update.update(~settings, a, code.editor);
      {
        ...code,
        editor,
      };
    };
    switch (action) {
    | CellAction(a) => update_code(model.current, update_cell(a))
    | SlideResult(id, a) =>
      on_slide(
        id,
        AgentSlide.result(~settings, ~background=background(id), a),
      )
    | AgentAction(id, a) =>
      on_slide(
        id,
        AgentSlide.update(
          ~settings,
          ~schedule_action=a => schedule_action(AgentAction(id, a)),
          ~background=background(id),
          ~calculate=calculate(id),
          a,
        ),
      )
    | DrvAction(a) =>
      let scratchpad = List.nth_exn(model.scratchpads, model.current);
      switch (scratchpad.kind) {
      | Drv(m) =>
        let* new_m =
          DerivationExerciseMode.Update.update(
            ~settings,
            ~schedule_action=a => schedule_action(DrvAction(a)),
            ~scratch_mode=true,
            ~keep_other=is_live_code_key(model.scratchpads),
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
      if (i != model.current) {
        abandon_current_drv();
        retain_code(model.scratchpads);
      };
      let* current = i |> Updated.return(~historic=false);
      Persist.hydrate_current(
        ~settings=settings.core,
        key_prefix(~is_documentation),
        {
          ...model,
          current,
        },
      );
    | AddSlide =>
      abandon_current_drv();
      retain_code(model.scratchpads);
      Updated.return(
        add_new_slide(
          ~kind=NewCode,
          ~settings=settings.core,
          model,
          is_documentation,
        ),
      );
    | AddDrvSlide =>
      abandon_current_drv();
      retain_code(model.scratchpads);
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
        let new_sp =
          ListUtil.remove_nth(model.current, model.scratchpads)
          |> Option.value(~default=model.scratchpads);

        abandon_slide(List.nth_exn(model.scratchpads, model.current));
        retain_code(new_sp);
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
      retain_other_code();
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
          retain_other_code();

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

  let restore = (~settings, ~schedule_action, model: Model.t) => {
    let restored_asked = ref([]);
    let asked = key =>
      switch (List.Assoc.find(restored_asked^, key, ~equal=String.equal)) {
      | Some(a) => a
      | None => asked_of(model, key)
      };
    {
      ...model,
      scratchpads:
        List.mapi(model.scratchpads, ~f=(i, sp: Scratchpad.t) =>
          switch (sp.kind) {
          | Code(slide) when !sp.dormant =>
            let key = Id.to_string(sp.id);
            let restored =
              AgentSlide.restore(
                ~settings,
                ~background=i != model.current,
                ~calculate=
                  (~settings, ~autoprobe_mode, ~is_edited, editor) => {
                    let editor =
                      calculate_slide(
                        ~schedule_action,
                        ~asked,
                        sp.id,
                        ~settings,
                        ~autoprobe_mode,
                        ~is_edited,
                        ~statics_mode=StaticsMode.Normal,
                        editor,
                      );
                    restored_asked :=
                      List.Assoc.add(
                        restored_asked^,
                        ~equal=String.equal,
                        key,
                        editor.result.asked,
                      );
                    editor;
                  },
                slide,
              );
            phys_equal(restored, slide)
              ? sp
              : {
                ...sp,
                kind: Code(restored),
              };
          | Code(_)
          | Drv(_) => sp
          }
        ),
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
      let new_ed =
        calculate_slide(
          ~schedule_action,
          ~asked=asked_of(model),
          scratchpad.id,
          ~settings,
          ~autoprobe_mode,
          ~is_edited,
          ~statics_mode,
          editor,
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
          ~keep_other=
            (key, owner_id) =>
              Option.equal(Int.equal, asked_of(model, key), Some(owner_id)),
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
          ~lines=true,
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
