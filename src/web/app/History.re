open Util;

let capped_undo_stack_size = 250;
let default_history_label = "Change";

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type state = Page.Model.t;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type snapshot = {
    page: state,
    group: int,
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type entry = Updated.t(snapshot);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    current: state,
    undo_stack: list(entry),
    redo_stack: list(entry),
    typing_group: int,
  };

  let equal = phys_equal;

  let load = () => {
    current: Page.Store.load(),
    undo_stack: [],
    redo_stack: [],
    typing_group: 0,
  };

  let reset = (~font_metrics=?, ()) => {
    current: Page.Model.reset(~font_metrics?, ()),
    undo_stack: [],
    redo_stack: [],
    typing_group: 0,
  };
};

module Update = {
  open Updated;

  /* Undo/redo keep the live environment (font metrics, held modifiers,
     viewport) rather than the snapshot's: a snapshot from before the first
     font measurement, or before a zoom, holds stale metrics. The culling
     range belongs to the live editor, so it is kept only when the restored
     state shows the same editor; otherwise it is reset to None for
     Main.seed_visible_rows to re-measure, as Page.update_model does on a
     slide or mode switch. */
  let keep_environment = (~from: Model.state, state: Model.state): Model.state => {
    let (f, g) = (from.globals, state.globals);
    let visible_rows =
      String.equal(
        Editors.Model.editor_key(from.editors),
        Editors.Model.editor_key(state.editors),
      )
        ? f.visible_rows : None;
    FontMetrics.equal(f.font_metrics, g.font_metrics)
    && Bool.equal(f.meta_down, g.meta_down)
    && Option.equal(Globals.VisibleRows.equal, visible_rows, g.visible_rows)
      ? state
      : {
        ...state,
        globals: {
          ...g,
          font_metrics: f.font_metrics,
          meta_down: f.meta_down,
          visible_rows,
        },
      };
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Page.Update.t;

  [@deriving (show({with_path: false}), sexp, yojson)]
  let update =
      (
        ~import_log,
        ~get_log_and,
        ~schedule_action: t => unit,
        action: t,
        model: Model.t,
      )
      : Updated.t(Model.t) =>
    switch (action) {
    | Globals(Undo) =>
      switch (model.undo_stack) {
      | [] =>
        print_endline("Cannot undo");
        model |> Updated.raise_invalid_action;
      | [x, ...rest] => {
          ...x,
          model: {
            current: keep_environment(~from=model.current, x.model.page),
            typing_group: model.typing_group + 1,
            undo_stack: rest,
            redo_stack: [
              {
                ...x,
                model: {
                  ...x.model,
                  page: model.current,
                },
              },
              ...model.redo_stack,
            ],
          },
        }
      }
    | Globals(Redo) =>
      switch (model.redo_stack) {
      | [] =>
        print_endline("Cannot redo");
        model |> Updated.raise_invalid_action;
      | [x, ...rest] => {
          ...x,
          model: {
            current: keep_environment(~from=model.current, x.model.page),
            typing_group: model.typing_group + 1,
            undo_stack: [
              {
                ...x,
                model: {
                  ...x.model,
                  page: model.current,
                },
              },
              ...model.undo_stack,
            ],
            redo_stack: rest,
          },
        }
      }
    | action =>
      let current =
        Page.Update.update(
          ~import_log,
          ~get_log_and,
          ~schedule_action,
          action,
          model.current,
        );
      /* Keep per-key snapshots for shortcuts and log replay. Navigation
         ends a typing run even when it does not push its own snapshot.
         Background measurements and saves do not interrupt typing. */
      let typing_group =
        switch (action) {
        | Refresh
        | Save
        | Globals(SetFontMetrics(_) | UpdateVisibleRows(_) | SetMetaDown(_)) =>
          model.typing_group
        | _ when Option.is_some(current.typed_text) => model.typing_group
        | _ => model.typing_group + 1
        };
      if (current.historic) {
        let new_stack: list(Model.entry) = [
          {
            ...current,
            model: {
              page: model.current,
              group: typing_group,
            },
            history_label:
              Some(
                Option.value(
                  ~default=default_history_label,
                  current.history_label,
                ),
              ),
          },
          ...model.undo_stack,
        ];
        let undo_stack =
          if (model.current.globals.settings.cap_undo_stack) {
            List.filteri(~f=(i, _) => i < capped_undo_stack_size, new_stack);
          } else {
            new_stack;
          };
        {
          ...current,
          model: {
            current: current.model,
            typing_group,
            undo_stack,
            redo_stack: [],
          },
        };
      } else {
        {
          ...current,
          model: {
            ...model,
            current: current.model,
            typing_group,
          },
        };
      };
    };

  let calculate =
      (
        ~schedule_action: t => unit,
        ~is_edited: bool,
        ~dynamics,
        model: Model.t,
      )
      : Model.t => {
    let current =
      model.current
      |> Page.Update.calculate(~schedule_action, ~is_edited, ~dynamics);
    /* Undo/redo depth for the Editor & Memory panel. Ordered after the calculate
       above, which syncs PerfMetrics' gating for this frame. */
    PerfMetrics.record_history(
      ~undo=model.undo_stack,
      ~redo=model.redo_stack,
    );
    {
      ...model,
      current,
    };
  };
};

module View = {
  open Js_of_ocaml;
  open Virtual_dom.Vdom;
  open Node;

  let visible_entries = 20;

  type row = {
    label: string,
    steps: int,
  };

  /* Undo stores newest first, redo oldest first. Keep each row's
     distance from the current state, counting the underlying edits. */
  let history_rows = (~undo, entries: list(Model.entry)) => {
    let rec collect = (left, steps, entries: list(Model.entry), rows) =>
      switch (entries) {
      | [] => (List.rev(rows), false)
      | _ when left == 0 => (List.rev(rows), true)
      | [entry, ...rest] =>
        let (label, count, rest) =
          switch (entry.typed_text) {
          | None => (
              Option.value(
                entry.history_label,
                ~default=default_history_label,
              ),
              1,
              rest,
            )
          | Some(_) =>
            let (run, rest) =
              List.split_while(entries, ~f=(e: Model.entry) =>
                e.model.group == entry.model.group
                && Option.is_some(e.typed_text)
              );
            let parts =
              List.filter_map(run, ~f=(e: Model.entry) => e.typed_text);
            let text = String.concat(undo ? List.rev(parts) : parts);
            (
              "Typed " ++ Yojson.Safe.to_string(`String(text)),
              List.length(run),
              rest,
            );
          };
        let steps = steps + count;
        collect(
          left - 1,
          steps,
          rest,
          [
            {
              label,
              steps,
            },
            ...rows,
          ],
        );
      };
    collect(visible_entries, 0, entries, []);
  };

  let open_history = () =>
    Dom_html.document##querySelector(
      Js.string("details.edit-history[open]"),
    );

  let contains = (panel: Js.t(Dom_html.element), target) =>
    Js.to_bool(
      Js.Unsafe.meth_call(panel, "contains", [|Js.Unsafe.inject(target)|]),
    );

  /* The native disclosure owns its open state. Capture Escape before the
   * editor handles it, and let outside pointer events reach their target. */
  let dismissal_listeners =
    lazy({
      let add_listener = (event, handle) => {
        let _: Dom_html.event_listener_id =
          Dom_html.addEventListenerWithOptions(
            Dom_html.document,
            event,
            ~capture=Js._true,
            Dom_html.handler(handle),
          );
        ();
      };
      add_listener(
        Dom_html.Event.make("pointerdown"),
        evt => {
          Js.Opt.iter(open_history(), panel =>
            Js.Opt.iter(evt##.target, target =>
              if (!contains(panel, target)) {
                panel##removeAttribute(Js.string("open"));
              }
            )
          );
          Js._true;
        },
      );
      add_listener(
        Dom_html.Event.keydown,
        evt => {
          let is_escape =
            Js.Optdef.to_option(evt##.key)
            |> Option.value_map(~default=false, ~f=key =>
                 String.equal(Js.to_string(key), "Escape")
               );
          if (is_escape) {
            Js.Opt.iter(
              open_history(),
              panel => {
                Js.Opt.iter(Dom_html.document##.activeElement, active =>
                  if (contains(panel, active)) {
                    Js.Opt.iter(
                      panel##querySelector(Js.string("summary")),
                      Haz3lcore.FocusEffect.focus_no_scroll,
                    );
                  }
                );
                panel##removeAttribute(Js.string("open"));
                Dom.preventDefault(evt);
                Dom_html.stopPropagation(evt);
              },
            );
          };
          Js._true;
        },
      );
    });

  let keep_editor_focus = Attr.on_mousedown(_ => Effect.Prevent_default);

  let history_section = (~inject, ~undo, entries) => {
    let (action, label, empty_message) =
      undo
        ? (Page.Update.Globals(Undo), "Undo", "No edits to undo.")
        : (Page.Update.Globals(Redo), "Redo", "No edits to redo.");
    let (visible, has_more) = history_rows(~undo, entries);
    let button =
      button(
        ~attrs=[
          Attr.create("type", "button"),
          List.is_empty(entries) ? Attr.disabled : Attr.empty,
          keep_editor_focus,
          Attr.on_click(evt
            /* Keyboard activation stays in the panel. A pointer action
             * returns focus after undo/redo has restored the active cell. */
            =>
              Js.Unsafe.coerce(evt)##.detail > 0
                ? Effect.Many([
                    Effect.of_sync_fun(
                      Haz3lcore.FocusEffect.schedule_editor,
                      (),
                    ),
                    inject(action),
                  ])
                : inject(action)
            ),
        ],
        [text(label)],
      );
    let list =
      switch (visible) {
      | [] => p([text(empty_message)])
      | _ => ol(List.map(visible, ~f=row => li([text(row.label)])))
      };
    let limit_note =
      !has_more
        ? []
        : [
          p(
            ~attrs=[Attr.class_("edit-history-limit")],
            [
              text(
                "Showing the first " ++ string_of_int(visible_entries) ++ ".",
              ),
            ],
          ),
        ];
    div(
      ~attrs=[Attr.class_("edit-history-section")],
      [button, list] @ limit_note,
    );
  };

  let edit_history = (~inject, model: Model.t) => {
    Lazy.force(dismissal_listeners);
    details(
      ~attrs=[Attr.class_("edit-history")],
      [
        summary(~attrs=[keep_editor_focus], [text("Edit history")]),
        div(
          ~attrs=[Attr.class_("edit-history-panel")],
          [
            history_section(~inject, ~undo=true, model.undo_stack),
            history_section(~inject, ~undo=false, model.redo_stack),
          ],
        ),
      ],
    );
  };

  let view =
      (
        ~log_model,
        ~get_log_and,
        ~inject: Update.t => Ui_effect.t(unit),
        model: Model.t,
      ) => {
    Page.View.view(
      ~log_model,
      ~get_log_and,
      ~inject,
      ~edit_history=edit_history(~inject, model),
      model.current,
    );
  };
};
