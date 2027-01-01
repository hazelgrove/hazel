open Util;
open Haz3lcore;
open Poly;

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    // Updated
    editor: CodeSelectable.Model.t,
    // Read-only
    taken_steps: list(Id.t),
    next_steps: list(Id.t),
    refls: list(Id.t),
  };
};

module Update = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = CodeSelectable.Update.t;
};

module Selection = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = CodeSelectable.Selection.t;

  let get_cursor_info = CodeSelectable.Selection.get_cursor_info;
};

module View = {
  type event =
    | MakeActive
    | TakeStep(int)
    | Refl(int);

  let deco =
      (
        ~syntax: CachedSyntax.t,
        ~font_metrics: FontMetrics.t,
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected_id: option(Id.t),
        ~enable_proof,
        signal: event => Ui_effect.t(unit),
        model: Model.t,
      ) => {
    open WebUtil;

    let click = (id, event, evt) =>
      switch (Pointer.Event.button(evt)) {
      | Left =>
        switch (
          TermData.extreme_measures(id, syntax.term_data, syntax.measured)
        ) {
        | None => Ui_effect.Ignore
        | Some(range) =>
          !enable_proof || selected_id == Some(id)
            ? signal(event) : inject(Select(PointToPoint(range)))
        }
      | MiddleWheel
      | Right
      | Back
      | Forward
      | Unknown(_) => Ui_effect.Ignore
      };

    let targets = (cls, event, ids) =>
      ids
      |> List.filter_mapi(~f=(i, id) =>
           TermData.root_tile(id, syntax.term_data)
           |> Option.map(~f=(t: Tile.t) =>
                div_c(
                  cls,
                  Arms.term(
                    ~attr=[
                      Attr.on_mousedown_js_of_ocaml(click(id, event(i))),
                    ],
                    ~font_metrics,
                    ~syntax,
                    t,
                  ),
                )
              )
         );

    let taken_steps = (taken_steps: list(Id.t)) =>
      taken_steps
      |> List.filter_map(~f=TermData.root_tile(_, syntax.term_data))
      |> List.map(~f=t =>
           div_c("step-taken", Arms.term(~font_metrics, ~syntax, t))
         );

    taken_steps(model.taken_steps)
    @ targets("step-next", i => TakeStep(i), model.next_steps)
    @ targets("step-refl", i => Refl(i), model.refls);
  };

  /* Steppers don't support probe dynamics - expressions shown are
     intermediate evaluation steps, not the main program being probed. */
  let view =
      (
        ~globals: Globals.t,
        ~inject,
        ~signal: event => 'a,
        ~overlays=[],
        ~selected,
        ~selected_id,
        ~_dynamics: Language.Dynamics.Map.t=Language.Dynamics.Map.empty,
        model: Model.t,
      ) => {
    CodeSelectable.View.view(
      ~label="Evaluation step",
      ~expand_selection=true,
      /* a step of an evaluation, not a program cell */
      ~lines=false,
      ~dynamics=Language.Dynamics.Map.empty,
      ~signal=
        fun
        | MakeActive => signal(MakeActive),
      ~edit_mode=
        EditMode.Editable({
          inject,
          escape: _ => Ui_effect.Ignore,
          take_focus: _ => Ui_effect.Ignore,
          focus: selected ? Some() : None,
        }),
      ~globals,
      ~overlays=
        overlays
        @ deco(
            ~syntax=model.editor.editor.syntax,
            ~font_metrics=globals.live.font_metrics,
            ~inject,
            ~selected_id,
            ~enable_proof=globals.settings.core.evaluation.enable_proof,
            signal,
            model,
          ),
      model.editor,
    );
  };
};
