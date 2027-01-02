open Util;

type current_exception =
  | Update(string)
  | Calculate(string)
  | View(string);

let last_exception: ref(option(exn)) = ref(None);
let current_exception: ref(option(current_exception)) = ref(None);
let last_known_good: ref(option(Logged.Model.t)) = ref(None);

let set_last_exception = exn => {
  last_exception := Some(exn);
};

let clear_last_exception = () => {
  last_exception := None;
};

let set_current_exception = exn_type => {
  current_exception := Some(exn_type);
};

let clear_current_exception = () => {
  current_exception := None;
};

module Model = {
  [@deriving (sexp, yojson)]
  type state = Logged.Model.t;

  [@deriving (sexp, yojson)]
  type t = {model: state};

  let equal = phys_equal;

  let load = () => { model: Logged.Model.load() };
};

module Update = {
  [@deriving (sexp, yojson)]
  type t = Logged.Update.t;

  let apply =
      (
        ~import_log,
        ~get_log_and,
        ~schedule_action: t => unit,
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) =>
    switch (action) {
    | Globals(ClearException) =>
      clear_last_exception();
      clear_current_exception();
      model |> Updated.return_quiet;
    | Globals(RethrowException) =>
      switch (last_exception^) {
      | None => model |> Updated.return_quiet
      | Some(exn) => raise(exn)
      }
    | Globals(RestoreLastKnownGood) =>
      switch (last_known_good^) {
      | Some(good_model) =>
        WorkerClient.cancel();
        clear_last_exception();
        clear_current_exception();
        Model.{ model: good_model } |> Updated.return_quiet;
      | None =>
        /* No known-good state (e.g. first render crashed).
           Redirect to #debug so the user can reset. */
        Js_of_ocaml.Dom_html.window##.location##replace(
          Js_of_ocaml.Js.string("#debug"),
        );
        Js_of_ocaml.Dom_html.window##.location##reload;
        model |> Updated.return_quiet;
      }
    | _ when Option.is_none(current_exception^) =>
      try({
        let updated =
          Logged.Update.update(
            ~import_log,
            ~get_log_and,
            ~schedule_action,
            action,
            model.model,
          );
        {
          ...updated,
          model: {
            model: updated.model,
          },
        };
      }) {
      | Haz3lcore.Action.Failure.Exception(t) =>
        printf(
          "ERROR: Action.Failure: %s\n",
          t |> Haz3lcore.Action.Failure.show,
        );
        model |> Updated.return_quiet;
      | Updated.InvalidAction =>
        print_endline("cannot perform action");
        model |> Updated.return_quiet;
      | exn =>
        set_last_exception(exn);
        let msg = Exn.to_string(exn);
        print_endline("CrashHandling: Caught exception in update: " ++ msg);
        set_current_exception(Update(msg));
        model |> Updated.return_quiet;
      }
    | _ => model |> Updated.return_quiet
    };

  /* The scheduler may already contain newer input when a reply or a
     deadline releases a command. Only Released may pass that barrier.
     Worker deliveries, frame refreshes and settings must still reach
     the current slide while a command is waiting for its answer. */
  let update =
      (~import_log, ~get_log_and, ~schedule_action, action: t, model: Model.t) => {
    let (released, action) =
      switch (action) {
      | Released(a) => (true, a)
      | Globals(_)
      | Editors(_)
      | ExplainThis(_)
      | MakeActive(_)
      | Benchmark(_)
      | Refresh
      | Start
      | Save => (false, action)
      };
    let replay = () => schedule_action(Page.Update.Released(action));
    let input =
      switch (action) {
      | Editors(
          Scratch(RefreshStatics | CellAction(ResultAction(Answer(_)))),
        ) =>
        false
      | Editors(
          SwitchMode(_) | ShowConfig(_) | Configuration(_) | Tutorial(_) |
          Exercises(_) |
          Scratch(
            AgentAction(_) | DrvAction(_) | SwitchSlide(_) | ResetCurrent |
            InitImportScratchpad(_) |
            FinishImportScratchpad(_) |
            Export |
            Encode |
            AddSlide |
            AddDrvSlide |
            RenameSlide |
            DeleteSlide |
            CellAction(
              MainEditor(_) |
              ResultAction(
                ToggleStepper | StepperAction(_) | EvalEditorAction(_) |
                SlideValue(_) |
                UpdateResult(_) |
                StartStreamingEval |
                MergeStreamingEval(_) |
                TheoremsAction(_),
              ),
            ),
          ),
        )
      | Globals(
          Undo | Redo | ActiveEditor(_) | JumpToTile(_) |
          JumpToTileInActiveEditor(_) |
          InitImportAll(_) |
          FinishImportAll(_) |
          Log(_) |
          RestoreLastKnownGood,
        )
      | MakeActive(_) => true
      | Globals(
          SetFontMetrics(_) | Set(_) | SetAgentGlobals(_) | ExportForInit |
          SetMetaDown(_) |
          SetSettingsFilter(_) |
          UpdateVisibleRows(_) |
          Redraw |
          RethrowException |
          ClearException,
        )
      | ExplainThis(_)
      | Released(_)
      | Benchmark(_)
      | Refresh
      | Start
      | Save => false
      };
    if (!released && input && SlideCheck.behind(replay)) {
      Updated.return_quiet(model);
    } else {
      let command =
        switch (action) {
        | Globals(ActiveEditor(key)) =>
          Some(CodeEditable.Update.Perform(key))
        | Editors(Scratch(CellAction(MainEditor(key)))) => Some(key)
        | Globals(
            SetFontMetrics(_) | Set(_) | SetAgentGlobals(_) | JumpToTile(_) |
            JumpToTileInActiveEditor(_) |
            InitImportAll(_) |
            FinishImportAll(_) |
            ExportForInit |
            Undo |
            Redo |
            Log(_) |
            SetMetaDown(_) |
            SetSettingsFilter(_) |
            UpdateVisibleRows(_) |
            Redraw |
            RethrowException |
            ClearException |
            RestoreLastKnownGood,
          )
        | Editors(
            SwitchMode(_) | ShowConfig(_) | Configuration(_) | Tutorial(_) |
            Exercises(_) |
            Scratch(
              RefreshStatics | AgentAction(_) | DrvAction(_) | SwitchSlide(_) |
              ResetCurrent |
              InitImportScratchpad(_) |
              FinishImportScratchpad(_) |
              Export |
              Encode |
              AddSlide |
              AddDrvSlide |
              RenameSlide |
              DeleteSlide |
              CellAction(ResultAction(_)),
            ),
          )
        | ExplainThis(_)
        | MakeActive(_)
        | Released(_)
        | Benchmark(_)
        | Refresh
        | Start
        | Save => None
        };
      let result =
        if (Option.exists(command, ~f=key =>
              SlideCheck.hold(
                ~replay,
                key,
                Page.Update.get_editor(model.model.current.current),
              )
            )) {
          Updated.return_quiet(~recalculate=true, model);
        } else {
          apply(~import_log, ~get_log_and, ~schedule_action, action, model);
        };
      if (released) {
        SlideCheck.advance();
      };
      result;
    };
  };
  let calculate =
      (
        ~schedule_action: t => unit,
        ~is_edited: bool,
        ~dynamics,
        previous_model: Model.t,
        model: Model.t,
      )
      : Model.t =>
    try({
      model:
        model.model
        |> Logged.Update.calculate(~schedule_action, ~is_edited, ~dynamics),
    }) {
    | exn =>
      set_last_exception(exn);
      let msg = Exn.to_string(exn);
      print_endline("CrashHandling: Caught exception in calculate: " ++ msg);
      set_current_exception(Calculate(msg));
      previous_model;
    };
};

module View = {
  open Virtual_dom.Vdom;
  open WebUtil.Node;

  let hsod_view =
      (
        ~title: string,
        ~msg: string,
        ~inject_backtrack: Ui_effect.t(unit),
        ~inject_rethrow: Ui_effect.t(unit),
      ) =>
    div(
      ~attrs=[Attr.class_("hsod-container")],
      [
        div(
          ~attrs=[Attr.class_("hsod")],
          [
            div(
              ~attrs=[Attr.class_("hsod-inner")],
              [
                div(
                  ~attrs=[Attr.class_("hsod-img")],
                  [
                    Node.img(
                      ~attrs=[
                        Attr.create("src", "img/dead-hazel.png"),
                        Attr.create("alt", "dead hazel"),
                      ],
                      (),
                    ),
                  ],
                ),
                div(
                  ~attrs=[Attr.class_("hsod-body")],
                  [
                    h1([Node.text(title)]),
                    pre([Node.text(msg)]),
                    div(
                      ~attrs=[Attr.class_("hsod-links")],
                      [
                        a(
                          ~attrs=[
                            Attr.create(
                              "href",
                              "https://github.com/hazelgrove/hazel/issues/new",
                            ),
                            Attr.create("target", "_blank"),
                            Attr.class_("hsod-link"),
                          ],
                          [Node.text("Report this issue on GitHub")],
                        ),
                        button(
                          ~attrs=[
                            Attr.create("type", "button"),
                            Attr.classes([
                              "hsod-button",
                              "hsod-button-primary",
                            ]),
                            Attr.on_click_js_of_ocaml(_ => inject_backtrack),
                          ],
                          [Node.text("Revert to previous state")],
                        ),
                        button(
                          ~attrs=[
                            Attr.create("type", "button"),
                            Attr.class_("hsod-button"),
                            Attr.on_click_js_of_ocaml(_ => inject_rethrow),
                          ],
                          [Node.text("Rethrow exception")],
                        ),
                      ],
                    ),
                  ],
                ),
              ],
            ),
          ],
        ),
      ],
    );

  let view =
      (~get_log_and, ~inject: Update.t => Ui_effect.t(unit), model: Model.t) =>
    switch (current_exception^) {
    | None =>
      try({
        let result = Logged.View.view(~get_log_and, ~inject, model.model);
        last_known_good := Some(model.model);
        result;
      }) {
      | exn =>
        set_last_exception(exn);
        let msg = Exn.to_string(exn);
        set_current_exception(View(msg));
        hsod_view(
          ~title="Exception during View",
          ~msg,
          ~inject_backtrack=inject(Globals(RestoreLastKnownGood)),
          ~inject_rethrow=inject(Globals(RethrowException)),
        );
      }
    | Some(View(msg)) =>
      hsod_view(
        ~title="Exception during View",
        ~msg,
        ~inject_backtrack=inject(Globals(RestoreLastKnownGood)),
        ~inject_rethrow=inject(Globals(RethrowException)),
      )
    | Some(Update(msg)) =>
      hsod_view(
        ~title="Exception during Update",
        ~msg,
        ~inject_backtrack=inject(Globals(ClearException)),
        ~inject_rethrow=inject(Globals(RethrowException)),
      )
    | Some(Calculate(msg)) =>
      hsod_view(
        ~title="Exception during Calculate",
        ~msg,
        ~inject_backtrack=inject(Globals(ClearException)),
        ~inject_rethrow=inject(Globals(RethrowException)),
      )
    };
};
