open Haz3lcore;
open Util;
open Poly;

/* A link never writes over a scratchpad. Its text goes to the first of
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
  let holds_shared = (sp: Slide.t) => {
    let sp =
      sp.dormant
        ? SlideStore.load_scratchpad(~settings, "scratch", sp.name) : sp;
    switch (sp.kind) {
    | Code({ editor, _ }) =>
      String.equal(CellEditor.Model.to_string(editor), shared)
    | Drv(_) => false
    };
  };
  let names = SlideDeck.scratchpad_names(model);
  let rec place = (n: int): SlideDeck.t => {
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
    | None when SlideStore.keys_are_free("scratch", ~names, candidate) => {
        current: List.length(model.scratchpads),
        scratchpads:
          model.scratchpads
          @ [Slide.mk_code(~name=candidate, ~editor, ())],
      }
    | Some((current, sp)) when holds_shared(sp) =>
      SlideStore.hydrate_current(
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
    (~settings: Language.CoreSettings.t, model: SlideDeck.t): SlideDeck.t =>
  switch (JsUtil.QueryParams.get_param("share")) {
  | None => model
  | Some(data) =>
    let name =
      JsUtil.QueryParams.get_param("name")
      |> Option.value(~default="Unknown Share");
    add_shared(~settings, ~name, ~text=StringUtil.decompress(data), model);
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

let export_scratch_slide = (model: SlideDeck.t): unit => {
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
    (scratchpad: Slide.t): list((string, option(string))) =>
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

let encode_scratch_slide = (model: SlideDeck.t): unit =>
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
      ~error="Slide name already in use. Please choose a different name.",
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
      model: SlideDeck.t,
      is_documentation: bool,
    )
    : SlideDeck.t => {
  let blank = name =>
    switch (kind) {
    | NewCode => Slide.blank_code(name)
    | NewDrv => Slide.blank_drv(~settings, name)
    };
  let add_empty_slide = (name): SlideDeck.t => {
    current: List.length(model.scratchpads),
    scratchpads: model.scratchpads @ [blank(name)],
  };
  let is_free =
    SlideStore.keys_are_free(
      key_prefix(~is_documentation),
      ~names=SlideDeck.scratchpad_names(model),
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
      model: SlideDeck.t,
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
      let* new_ed =
        CellEditor.Update.update(~settings, ~mode=Editable, a, editor);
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
    SlideStore.hydrate_current(
      ~settings=settings.core,
      key_prefix(~is_documentation),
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
        ~is_free=
          SlideStore.keys_are_free(
            key_prefix(~is_documentation),
            ~names=
              SlideDeck.scratchpad_names(model)
              |> List.filteri(~f=(i, _) => i != model.current),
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

      let m: SlideDeck.t =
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
          : SlideStore.hydrate_current(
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
      WorkerClient.cancel();
      let new_sp =
        switch (
          is_documentation
            ? Init.find_documentation_drv_spec(scratchpad.name) : None
        ) {
        | Some(spec) =>
          Slide.mk_drv(~settings=settings.core, scratchpad.name, spec)
        | None =>
          Slide.blank_drv(~settings=settings.core, scratchpad.name)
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
      model: SlideDeck.t,
    )
    : SlideDeck.t => {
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
