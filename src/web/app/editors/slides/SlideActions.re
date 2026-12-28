open Haz3lcore;
open Util;
open Poly;

/* A link never writes over a slide. Its text goes to the first of
   "name", "name (shared)", "name (shared 2)", ... that is free; one of these
   that already holds the text, as after a reload of the link, is opened
   instead. */
let add_shared =
    (
      ~settings: Language.CoreSettings.t,
      ~name: string,
      ~text: string,
      model: SlideDeck.t,
    )
    : SlideDeck.t => {
  /* Share carries editor text. Supply the writer's newline that the
     backup reader removes, even when the editor ends in a newline. */
  let editor =
    PersistentZipper.of_text(text ++ "\n")
    |> CellEditor.Model.from_persistent_zipper(~root=Exp)
    |> CellEditor.Model.unpersist(~settings);
  let shared = CellEditor.Model.to_string(editor);
  let holds_shared = (sp: Slide.t) => {
    let sp =
      sp.dormant ? SlideStore.load_slide(~settings, Scratch, sp.name) : sp;
    switch (sp.kind) {
    | Code({ editor, _ }) =>
      String.equal(CellEditor.Model.to_string(editor), shared)
    | Drv(_) => false
    };
  };
  let names = SlideDeck.names(model);
  let rec place = (n: int): SlideDeck.t => {
    let candidate =
      switch (n) {
      | 0 => name
      | 1 => name ++ " (shared)"
      | n => name ++ " (shared " ++ string_of_int(n) ++ ")"
      };
    switch (
      List.findi(model.slides, ~f=(_, sp) =>
        String.equal(sp.name, candidate)
      )
    ) {
    | None when SlideStore.keys_are_free(Scratch, ~names, candidate) =>
      SlideDeck.append(model, Slide.mk_code(~name=candidate, ~editor, ()))
    | Some((current, sp)) when holds_shared(sp) =>
      SlideStore.hydrate_current(
        ~settings,
        Scratch,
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
    (~settings: Language.CoreSettings.t, model: SlideDeck.t): SlideDeck.t =>
  switch (JsUtil.QueryParams.get_param("share")) {
  | None => model
  | Some(data) =>
    let name =
      JsUtil.QueryParams.get_param("name")
      |> Option.value(~default="Unknown Share");
    switch (StringUtil.decompress(data)) {
    | text => add_shared(~settings, ~name, ~text, model)
    /* Exceptions are an open type, and whichever one decoding raises, the
       link has no text to open. */
    | exception _ =>
      prerr_endline("Ignoring share link with invalid URL encoding.");
      model;
    };
  };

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

let export_current = (model: SlideDeck.t): unit => {
  let slide = SlideDeck.current(model);
  switch (slide.kind) {
  | Code({ editor, _ }) =>
    let persistent = CellEditor.Model.persist(editor);
    let data =
      persistent
      |> CellEditor.Model.sexp_of_persistent
      |> Sexplib.Sexp.to_string;
    let current_name = slide.name;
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
let share_params = (slide: Slide.t): list((string, option(string))) =>
  switch (slide.kind) {
  | Code({ editor, _ }) => [
      ("name", Some(slide.name)),
      (
        "share",
        Some(editor |> CellEditor.Model.to_string |> StringUtil.compress),
      ),
    ]
  | Drv(_) => [("name", None), ("share", None)]
  };

let encode_current = (model: SlideDeck.t): unit =>
  SlideDeck.current(model)
  |> share_params
  |> List.iter(~f=((name, value)) =>
       JsUtil.QueryParams.set_param(name, value)
     );

let mode = (~is_documentation): SlideStore.mode =>
  is_documentation ? Documentation : Scratch;

let rec prompt_slide_name =
        (~error: option(string)=?, ~is_free: string => bool, default: string)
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
      ~error="Slide name already in use. Please choose a different name.",
      ~is_free,
      name,
    )
  | Some(_)
  | None => new_name
  };
};

/* Kind of slide to create. Code is the default ("Scratchpad N");
   Drv creates a blank derivation slide with the same auto-naming scheme. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type new_slide_kind =
  | NewCode
  | NewDrv;

let add_new_slide =
    (
      ~kind: new_slide_kind,
      ~settings: Language.CoreSettings.t,
      ~is_documentation: bool,
      model: SlideDeck.t,
    )
    : SlideDeck.t => {
  let blank = name =>
    switch (kind) {
    | NewCode => Slide.blank_code(name)
    | NewDrv => Slide.blank_drv(~settings, name)
    };
  let add_empty_slide = name => SlideDeck.append(model, blank(name));
  let is_free =
    SlideStore.keys_are_free(
      mode(~is_documentation),
      ~names=SlideDeck.names(model),
    );
  switch (is_documentation) {
  | false =>
    let prefix =
      switch (kind) {
      | NewCode => "Scratchpad"
      | NewDrv => "Derivation"
      };
    SlideStore.next_name(~is_free, prefix) |> add_empty_slide;
  | true =>
    switch (prompt_slide_name(~is_free, "New Slide Name")) {
    | None => model // Prompt cancelled so no new slide created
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
      model: SlideDeck.t,
    ) => {
  let add = kind => {
    let added =
      add_new_slide(~kind, ~settings=settings.core, ~is_documentation, model);
    /* A cancelled prompt adds nothing, so there is nothing to undo and what
       runs goes on. */
    if (phys_equal(added, model)) {
      model |> return_quiet;
    } else {
      WorkerClient.cancel();
      return(added);
    };
  };
  switch (action) {
  | AgentAction(a) =>
    let slide = SlideDeck.current(model);
    switch (slide.kind) {
    | Code({ editor, agent }) =>
      let schedule_agent = (a: Agent.Update.Action.t) =>
        schedule_action(AgentAction(a));
      let (new_agent, updated_editor) =
        Agent.Update.update(a, agent, editor, settings, schedule_agent);
      let* new_ed = updated_editor;
      SlideDeck.replace_current(
        model,
        {
          ...slide,
          kind:
            Code({
              editor: new_ed,
              agent: new_agent,
            }),
        },
      );
    | Drv(_) => model |> return_quiet
    };
  | CellAction(a) =>
    let slide = SlideDeck.current(model);
    switch (slide.kind) {
    | Code({ editor, agent }) =>
      let* new_ed =
        CellEditor.Update.update(~settings, ~mode=Editable, a, editor);
      SlideDeck.replace_current(
        model,
        {
          ...slide,
          kind:
            Code({
              editor: new_ed,
              agent,
            }),
        },
      );
    | Drv(_) => model |> return_quiet
    };
  | DrvAction(a) =>
    let slide = SlideDeck.current(model);
    switch (slide.kind) {
    | Drv(m) =>
      let* new_m =
        DerivationExerciseMode.Update.update(
          ~settings,
          ~schedule_action=a => schedule_action(DrvAction(a)),
          ~scratch_mode=true,
          a,
          m,
        );
      SlideDeck.replace_current(
        model,
        {
          ...slide,
          kind: Drv(new_m),
        },
      );
    | Code(_) => model |> return_quiet
    };
  | RefreshStatics =>
    CodeWithStatics.StaticsDebounce.force_on_next := true;
    model |> Updated.return_quiet(~recalculate=true);
  | SwitchSlide(i) =>
    let* current = Paging.switch_to(i);
    SlideStore.hydrate_current(
      ~settings=settings.core,
      mode(~is_documentation),
      {
        ...model,
        current,
      },
    );
  | AddSlide => add(NewCode)
  | AddDrvSlide => add(NewDrv)
  | RenameSlide =>
    let current = SlideDeck.current(model);
    let new_name =
      prompt_slide_name(
        ~is_free=
          SlideStore.keys_are_free(
            mode(~is_documentation),
            ~names=
              SlideDeck.names(model)
              |> List.filteri(~f=(i, _) => i != model.current),
          ),
        current.name,
      );

    switch (new_name) {
    | None => model |> return_quiet
    | Some(name) when String.equal(name, current.name) =>
      model |> return_quiet
    | Some(name) =>
      return(
        SlideDeck.replace_current(
          model,
          {
            ...current,
            name,
          },
        ),
      )
    };
  | DeleteSlide =>
    let confirmed =
      JsUtil.confirm(
        "Are you SURE you want to delete this slide? You will lose any existing code that you have written, and course staff have no way to restore it!",
      );
    if (confirmed) {
      let remaining =
        ListUtil.remove_nth(model.current, model.slides)
        |> Option.value(~default=model.slides);

      let m: SlideDeck.t =
        List.is_empty(remaining)
          ? add_new_slide(
              ~kind=NewCode,
              ~settings=settings.core,
              ~is_documentation,
              {
                ...model,
                slides: [],
              },
            )
          : SlideStore.hydrate_current(
              ~settings=settings.core,
              mode(~is_documentation),
              {
                slides: remaining,
                current: max(model.current - 1, 0),
              },
            );
      /* A deck always has a slide. Without a name for a new one, the last
         one stays. */
      if (List.is_empty(m.slides)) {
        model |> return_quiet;
      } else {
        WorkerClient.cancel();
        return(m);
      };
    } else {
      model |> return_quiet;
    };

  | ResetCurrent =>
    let slide = SlideDeck.current(model);
    switch (slide.kind) {
    | Code({ agent, _ }) =>
      let editor =
        if (is_documentation) {
          Init.default_documentation_slide_name(slide.name)
          |> CellEditor.Model.unpersist;
        } else {
          Slide.blank_editor();
        };
      return(
        SlideDeck.replace_current(
          model,
          {
            ...slide,
            kind:
              Code({
                editor,
                agent,
              }),
          },
        ),
      );
    | Drv(_) =>
      WorkerClient.cancel();
      let replacement =
        switch (
          is_documentation
            ? Init.find_documentation_drv_spec(slide.name) : None
        ) {
        | Some(spec) =>
          Slide.mk_drv(~settings=settings.core, slide.name, spec)
        | None => Slide.blank_drv(~settings=settings.core, slide.name)
        };
      return(SlideDeck.replace_current(model, replacement));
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
      let slide = SlideDeck.current(model);
      switch (slide.kind) {
      | Code({ agent, _ }) =>
        switch (Store.decode(CellEditor.Model.persistent_of_sexp, data)) {
        | None =>
          JsUtil.alert("This file cannot be imported: it is not a slide.");
          model |> return_quiet;
        | Some(persistent) =>
          return(
            SlideDeck.replace_current(
              model,
              {
                ...slide,
                kind:
                  Code({
                    editor:
                      CellEditor.Model.unpersist(
                        ~settings=settings.core,
                        persistent,
                      ),
                    agent,
                  }),
              },
            ),
          )
        }
      | Drv(_) => model |> return_quiet
      };
    };
  | Export =>
    export_current(model);
    model |> Updated.return_quiet;
  | Encode =>
    encode_current(model);
    model |> Updated.return_quiet;
  };
};

let calculate =
    (
      ~settings,
      ~autoprobe_mode,
      ~schedule_action,
      ~is_edited,
      model: SlideDeck.t,
    )
    : SlideDeck.t => {
  let slide = SlideDeck.current(model);
  switch (slide.kind) {
  | Code({ editor, agent }) =>
    /* Consumed per-kind: Drv slides delegate to
       DerivationExerciseMode.Update.calculate, which consumes the shared
       debounce itself; consuming it here too would swallow force_on_next
       before RefreshStatics reaches the derivation. */
    let statics_mode =
      CodeWithStatics.StaticsDebounce.consume(~is_edited, ~schedule_refresh=() =>
        schedule_action(RefreshStatics)
      );
    let requests = EvalRequest.mk();
    let new_ed =
      CellEditor.Update.calculate(
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~statics_mode,
        ~queue_worker=Some(EvalRequest.queue(requests, "")),
        ~stitch=Fn.id,
        editor,
      );
    let dispatch = (_key, action) =>
      schedule_action(CellAction(ResultAction(action)));
    EvalRequest.send(requests, ~pos_of_key=Fn.id, ~dispatch);
    SlideDeck.replace_current(
      model,
      {
        ...slide,
        kind:
          Code({
            editor: new_ed,
            agent,
          }),
      },
    );
  | Drv(m) =>
    let new_m =
      DerivationExerciseMode.Update.calculate(
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~schedule_action=a => schedule_action(DrvAction(a)),
        m,
      );
    SlideDeck.replace_current(
      model,
      {
        ...slide,
        kind: Drv(new_m),
      },
    );
  };
};
