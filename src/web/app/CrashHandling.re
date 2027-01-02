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

  let map_page =
      (f: Page.Model.t => Page.Model.t, state: Model.state): Model.state => {
    ...state,
    current: {
      ...state.current,
      current: f(state.current.current),
    },
  };

  let keep_environment =
      (~live_rows=?, ~from: Model.state, state: Model.state): Model.state =>
    map_page(
      Page.Model.keep_environment(~live_rows?, ~from=from.current.current),
      state,
    );

  /* The crash screen hears no key releases, and drops the SetMetaDown that a
     window blur sends, so nothing counts as held on leaving it. */
  let release_modifier: Model.state => Model.state =
    map_page(page =>
      Page.Model.with_live(
        {
          ...page.globals.live,
          meta_down: false,
        },
        page,
      )
    );

  /* The error screen drops page actions, including worker replies that
     have already retired their requests. On either way back, let pending
     cells ask again even if the program itself has not changed. */
  let leave_error_screen = () => {
    WorkerClient.cancel();
    clear_last_exception();
    clear_current_exception();
  };

  let update =
      (
        ~import_log,
        ~get_log_and,
        ~schedule_action: t => unit,
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) => {
    let apply =
      Logged.Update.update(
        ~import_log,
        ~get_log_and,
        ~schedule_action,
        action,
      );
    switch (action) {
    | Globals(Log(LogCleared(_))) =>
      /* A database commit outlives a crash. Recovery can resume either
         snapshot, and Logged checks the replay ID separately for each. */
      let cleared = state => apply(state).model;
      last_known_good := Option.map(last_known_good^, ~f=cleared);
      Model.{ model: cleared(model.model) } |> Updated.return_quiet;
    | Globals(ClearException) =>
      leave_error_screen();
      Model.{ model: release_modifier(model.model) } |> Updated.return_quiet;
    | Globals(RethrowException) =>
      switch (last_exception^) {
      | None => model |> Updated.return_quiet
      | Some(exn) => raise(exn)
      }
    | Globals(RestoreLastKnownGood) =>
      switch (last_known_good^) {
      | Some(good_model) =>
        leave_error_screen();
        /* Not the live culling range: scrolling to a probe whose view
           crashes would bring it straight back. The snapshot's range is the
           one that drew. */
        Model.{
          model:
            keep_environment(~live_rows=false, ~from=model.model, good_model)
            |> release_modifier,
        }
        |> Updated.return_quiet;
      | None =>
        /* No known-good state (e.g. first render crashed).
           Redirect to #debug so the user can reset. */
        Js_of_ocaml.Dom_html.window##.location##replace(
          Js_of_ocaml.Js.string("#debug"),
        );
        Js_of_ocaml.Dom_html.window##.location##reload;
        model |> Updated.return_quiet;
      }
    /* All other actions belong to the editor, which is inactive until
       recovery. Only the controls and commit above run on the crash screen. */
    | _ when Option.is_none(current_exception^) =>
      try({
        let updated = apply(model.model);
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
          t |> Haz3lcore.Action.Failure.message,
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
      { model: keep_environment(~from=model.model, previous_model.model) };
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

  /* Not on the crash screen: it shows no code, so the page would ask to forget
     its rows, and as Update.update drops that, ask again at each frame. */
  let follow_rows = (model: Model.t): option(Update.t) =>
    switch (current_exception^) {
    | Some(_) => None
    | None => Page.View.follow_rows(model.model.current.current)
    };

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
