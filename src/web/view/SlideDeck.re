open Util;
open Haz3lcore;
open Poly;

/* A mode's slides: which one is current, and managing them. */

module Scratchpad = ScratchModel.Scratchpad;
module Model = ScratchModel.Model;
module Persist = ScratchPersist;

module Action = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | SwitchSlide(int)
    /* deferred slide hydration: SwitchSlide shows a loading frame first */
    | HydrateCurrent
    | ResetCurrent
    | InitImportScratchpad([@opaque] Js_of_ocaml.Js.t(Js_of_ocaml.File.file))
    | FinishImportScratchpad(option(string))
    | Export
    | Encode
    | AddSlide
    | AddDrvSlide
    | RenameSlide
    | DeleteSlide;
};

open Action;

let integrate_share =
    (~settings: Language.CoreSettings.t, model: Model.t): Model.t => {
  let share_name =
    switch (JsUtil.QueryParams.get_param("name")) {
    | None => "Unknown Share"
    | Some(name) => name
    };
  switch (JsUtil.QueryParams.get_param("share")) {
  | None => model
  | Some(data) =>
    let shared_text = data |> StringUtil.decompress;
    /* zipper: "" = the intentional text path (share links carry only
       text); a non-empty sentinel would take the sexp arm and print the
       stale-serialization warning on every share-link load */
    let shared: PersistentZipper.t = {
      zipper: "",
      backup_text: shared_text,
    };
    /* a world's link carries its members, at a module root */
    let shared: CellEditor.Model.persistent = {
      editor: {
        root:
          JsUtil.QueryParams.get_param("root") == Some("mod") ? Mod : Exp,
        zipper: shared,
      },
      result: EvalResult.Model.init |> EvalResult.Model.persist,
    };
    let (editor, world) =
      Persist.open_text(
        ~settings,
        ~prefix=ScratchModel.prefix(Scratch),
        ~name=share_name,
        shared,
      );
    let new_sp = Scratchpad.mk_code(~name=share_name, ~editor, ~world?, ());
    Model.{
      current: List.length(model.scratchpads),
      scratchpads: model.scratchpads @ [new_sp],
    };
  };
};

let export_scratch_slide = (model: Model.t): unit => {
  let scratchpad = List.nth_exn(model.scratchpads, model.current);
  switch (scratchpad.kind) {
  | Code(code) =>
    let persistent = CellEditor.Model.persist(WorldSlide.own_editor(code));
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

let encode_scratch_slide = (model: Model.t): unit => {
  let scratchpad = List.nth_exn(model.scratchpads, model.current);
  JsUtil.QueryParams.set_param("name", scratchpad.name);
  switch (scratchpad.kind) {
  | Code(code) =>
    let c = WorldSlide.own_editor(code) |> CellEditor.Model.to_string;
    JsUtil.QueryParams.set_param(
      "root",
      Option.is_none(code.world) ? "exp" : "mod",
    );
    JsUtil.QueryParams.set_param("share", StringUtil.compress(c));
  | Drv(_) => ()
  };
};
let rec prompt_slide_name =
        (
          ~error: option(string)=?,
          ~existing_scratchpads: Seq.t(string),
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

  if (existing_scratchpads |> Seq.exists(name => Some(name) == new_name)) {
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
[@deriving (show({with_path: false}), sexp, yojson)]
type new_slide_kind =
  | NewCode
  | NewDrv;

let add_new_slide =
    (
      ~kind: new_slide_kind,
      ~settings: Language.CoreSettings.t,
      model: Model.t,
      deck: ScratchModel.deck,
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
  switch (deck) {
  | Scratch =>
    let prefix =
      switch (kind) {
      | NewCode => "Scratchpad"
      | NewDrv => "Derivation"
      };
    let used_numbers =
      model.scratchpads
      |> List.filter_map(~f=(s: Scratchpad.t) => {
           switch (String.split(~on=' ', s.name)) {
           | [p, num] when p == prefix => int_of_string_opt(num)
           | _ => None
           }
         });
    let unused_ids =
      Seq.filter(
        i => !List.mem(used_numbers, i, ~equal=Poly.equal),
        Seq.ints(1),
      );
    let new_number =
      Seq.uncons(unused_ids)
      |> Option.value_exn  // This is safe because unused_ids is infinite
      |> fst;

    add_empty_slide(prefix ++ " " ++ string_of_int(new_number));
  | Documentation
  | World =>
    let new_name =
      prompt_slide_name(
        ~existing_scratchpads=
          model.scratchpads
          |> Stdlib.List.to_seq
          |> Seq.map((s: Scratchpad.t) => s.name),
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
      ~settings: Settings.t,
      ~schedule_action: Action.t => unit,
      ~deck: ScratchModel.deck,
      action: Action.t,
      model: Model.t,
    )
    : Updated.t(Model.t) => {
  Updated.(
    switch (action) {
    | SwitchSlide(i) =>
      WorkerClient.cancel();
      /* hydration is slow on large slides, so paint a loading frame
         first; schedule_action drains before the next render, so defer
         via a real timer */
      ignore(
        Js_of_ocaml.Dom_html.window##setTimeout(
          Js_of_ocaml.Js.wrap_callback(() => schedule_action(HydrateCurrent)),
          30.,
        ),
      );
      {
        ...model,
        current: i,
      }
      |> Updated.return(~historic=false);
    | HydrateCurrent =>
      let model =
        switch (deck) {
        /* one program: it moves to the slide switched to */
        | World => WorldDeck.hydrate_current(~settings=settings.core, model)
        | Scratch
        | Documentation =>
          Persist.hydrate_current(
            ~settings=settings.core,
            ScratchModel.prefix(deck),
            model,
          )
        };
      model |> Updated.return(~historic=false);
    /* the world tree's slides are its modules: a new one is a Scratch
       slide, and a deleted one leaves the tree (renaming, resetting and
       importing one: not yet) */
    | AddSlide when deck == World =>
      WorkerClient.cancel();
      WorldDeck.add_scratch(~settings=settings.core, model) |> Updated.return;
    | DeleteSlide when deck == World =>
      JsUtil.confirm(
        "Are you SURE you want to delete this slide? You will lose any existing code that you have written, and course staff have no way to restore it!",
      )
        ? {
          WorkerClient.cancel();
          WorldDeck.delete_current(~settings=settings.core, model)
          |> Updated.return;
        }
        : model |> return_quiet
    | RenameSlide when deck == World =>
      let current = List.nth_exn(model.scratchpads, model.current);
      switch (
        prompt_slide_name(
          ~existing_scratchpads=
            model.scratchpads
            |> Stdlib.List.to_seq
            |> Seq.map((s: Scratchpad.t) => s.name)
            |> Seq.filter(n => n != current.name),
          current.name,
        )
      ) {
      | Some(name) when name != current.name =>
        WorldDeck.rename_current(~settings=settings.core, name, model)
        |> Updated.return
      | Some(_)
      | None => model |> return_quiet
      };
    | AddDrvSlide
    | ResetCurrent
    | InitImportScratchpad(_)
    | FinishImportScratchpad(_) when deck == World => model |> return_quiet
    | AddSlide =>
      WorkerClient.cancel();
      Updated.return(
        add_new_slide(~kind=NewCode, ~settings=settings.core, model, deck),
      );
    | AddDrvSlide =>
      WorkerClient.cancel();
      Updated.return(
        add_new_slide(~kind=NewDrv, ~settings=settings.core, model, deck),
      );
    | RenameSlide =>
      let current = List.nth_exn(model.scratchpads, model.current);
      let new_name =
        prompt_slide_name(
          ~existing_scratchpads=
            model.scratchpads
            |> Stdlib.List.to_seq
            |> Seq.zip(Seq.ints(0))
            |> Seq.filter(((idx, _)) => idx != model.current)
            |> Seq.map(snd)
            |> Seq.map((s: Scratchpad.t) => s.name),
          current.name,
        );

      switch (new_name) {
      | None => model |> return_quiet
      | Some(new_name) when new_name == current.name => model |> return_quiet
      | Some(new_name) =>
        Persist.rename_slide(
          ScratchModel.prefix(deck),
          current.name,
          new_name,
        );
        Model.map_current(
          sp =>
            {
              ...sp,
              name: new_name,
            },
          model,
        )
        |> Updated.return;
      };
    | DeleteSlide =>
      let confirmed =
        JsUtil.confirm(
          "Are you SURE you want to delete this slide? You will lose any existing code that you have written, and course staff have no way to restore it!",
        );
      if (confirmed) {
        WorkerClient.cancel();
        Persist.forget_slide(
          ScratchModel.prefix(deck),
          List.nth_exn(model.scratchpads, model.current).name,
        );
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
                deck,
              )
            : Persist.hydrate_current(
                ~settings=settings.core,
                ScratchModel.prefix(deck),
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
      | Code({agent, _}) =>
        let source =
          switch (deck) {
          | Scratch =>
            CellEditor.Model.mk(Editor.Model.mk(Zipper.init(), ~root=Exp))
            |> CellEditor.Model.persist
          | Documentation
          | World => Init.default_documentation_slide_name(scratchpad.name)
          };
        let* (data, world) =
          Persist.open_text(
            ~settings=settings.core,
            ~prefix=ScratchModel.prefix(deck),
            ~name=scratchpad.name,
            source,
          )
          |> Updated.return;
        Model.with_current_kind(
          Code({
            program: Whole(data),
            view: SlideView.init,
            agent,
            lib: None,
            lib_gen: 0,
            world,
            lens: None,
          }),
          model,
        );
      | Drv(_) =>
        Model.map_current(
          _ => Scratchpad.blank_drv(~settings=settings.core, scratchpad.name),
          model,
        )
        |> Updated.return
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
        | Code({agent, _}) =>
          let (new_data, world) =
            data
            |> Sexplib.Sexp.of_string
            |> CellEditor.Model.persistent_of_sexp
            |> Persist.open_text(
                 ~settings=settings.core,
                 ~prefix=ScratchModel.prefix(deck),
                 ~name=scratchpad.name,
               );

          Model.with_current_kind(
            Code({
              program: Whole(new_data),
              view: SlideView.init,
              agent,
              lib: None,
              lib_gen: 0,
              world,
              lens: None,
            }),
            model,
          )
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
    }
  );
};
