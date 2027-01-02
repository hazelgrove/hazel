open Util;
open Language;
open StepInterface;
open Calc.Syntax;
open OptUtil.Syntax;
open Poly;

/* Note[Matt]: I've defined the types outside the modules here,
   this is in case we ever want to parameterize the types in
   the future, it'll be easier to please the OCaml compiler. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type step_kind_model =
  | SingleStep(SingleStep.model'(step_model))
  | InductionStep(InductionStep.model'(step_model))
  | ForallStep(ForallStep.model'(step_model))
  | MissingStep(MissingStep.Model.t)
  | AxiomStep(AxiomStep.model'(step_model))
  | AlgebriteStep(AlgebriteStep.model'(step_model))

and step_model = {
  width: int,
  // Calculated
  expr: Calc.saved(Exp.t),
  editor: Calc.saved(CodeSelectable.Model.t), // Also Updated.
  // Updated
  step_kind: step_kind_model,
  next_step: option(step_model),
  // Calculated
  hidden: Calc.saved(bool),
  proof_validity: Calc.saved(option(bool)),
  editor_info_map: Calc.saved(Statics.Map.t),
};

let init_step = {
  width: Haz3lcore.PrettySegment.default_settings.width,
  expr: Calc.Pending,
  editor: Calc.Pending,
  step_kind: MissingStep(MissingStep.Model.init),
  next_step: None,
  hidden: Calc.Pending,
  proof_validity: Calc.Pending,
  editor_info_map: Calc.Pending,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent_step_kind =
  | SingleStep(SingleStep.persistent'(persistent_step))
  | InductionStep(InductionStep.persistent'(persistent_step))
  | ForallStep(ForallStep.persistent'(persistent_step))
  | MissingStep(MissingStep.Model.persistent)
  | AxiomStep(AxiomStep.persistent'(persistent_step))
  | AlgebriteStep(AlgebriteStep.persistent'(persistent_step))

and persistent_step = {
  step_kind: persistent_step_kind,
  next_step: option(persistent_step),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type step_kind_action =
  | SingleStep(SingleStep.action'(step_action))
  | InductionStep(InductionStep.action'(step_action))
  | ForallStep(ForallStep.action'(step_action))
  | MissingStep(MissingStep.Update.t)
  | AxiomStep(AxiomStep.action'(step_action))
  | AlgebriteStep(AlgebriteStep.action'(step_action))

and step_action =
  | Resize(int)
  | StepKindAction(step_kind_action)
  | EditorAction(CodeSelectable.Update.t)
  | NextStep(step_action)
  | RemoveStep
  | StepForward(int)
  | AddInduction(option(Exp.t))
  | AddForall
  | AddAxiomStep(string, int, Exp.t, Direction.t, string)
  | AddAlgebriteStep(int, Exp.t, Exp.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type step_kind_focus =
  | SingleStep(SingleStep.focus'(step_focus))
  | InductionStep(InductionStep.focus'(step_focus))
  | ForallStep(ForallStep.focus'(step_focus))
  | MissingStep(MissingStep.Selection.t)
  | AxiomStep(AxiomStep.focus'(step_focus))
  | AlgebriteStep(AlgebriteStep.focus'(step_focus))

and step_focus =
  | StepKindFocus(step_kind_focus)
  | Here(CodeSelectable.Selection.t)
  | Next(step_focus);

module rec StepKind: {
  include
    STEP with
      type model = step_kind_model and
      type persistent = persistent_step_kind and
      type action = step_kind_action and
      type focus = step_kind_focus;

  let is_missing_step: step_kind_model => bool;
} = {
  /* The StepKind code here is almost all dispatch to the
     individual step modules. */

  module SingleStep = SingleStep.F(Stepper);
  module InductionStep = InductionStep.F(Stepper);
  module ForallStep = ForallStep.F(Stepper);
  module MissingStep = MissingStep; // This could be functorized too.
  module AxiomStep = AxiomStep.F(Stepper);
  module AlgebriteStep = AlgebriteStep.F(Stepper);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = step_kind_model;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = persistent_step_kind;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = step_kind_action;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus = step_kind_focus;

  let persist = (model: model): persistent => {
    switch (model) {
    | SingleStep(m) => SingleStep(SingleStep.persist(m))
    | InductionStep(m) => InductionStep(InductionStep.persist(m))
    | ForallStep(m) => ForallStep(ForallStep.persist(m))
    | MissingStep(m) => MissingStep(MissingStep.Model.persist(m))
    | AxiomStep(m) => AxiomStep(AxiomStep.persist(m))
    | AlgebriteStep(m) => AlgebriteStep(AlgebriteStep.persist(m))
    };
  };

  let unpersist = (p: persistent): model => {
    switch (p) {
    | SingleStep(m) => SingleStep(SingleStep.unpersist(m))
    | InductionStep(m) => InductionStep(InductionStep.unpersist(m))
    | ForallStep(m) => ForallStep(ForallStep.unpersist(m))
    | MissingStep(m) => MissingStep(MissingStep.Model.unpersist(m))
    | AxiomStep(m) => AxiomStep(AxiomStep.unpersist(m))
    | AlgebriteStep(m) => AlgebriteStep(AlgebriteStep.unpersist(m))
    };
  };

  let drop_caches = (model: model): model => {
    switch (model) {
    | SingleStep(m) => SingleStep(SingleStep.drop_caches(m))
    | InductionStep(m) => InductionStep(InductionStep.drop_caches(m))
    | ForallStep(m) => ForallStep(ForallStep.drop_caches(m))
    | MissingStep(m) => MissingStep(MissingStep.Model.drop_caches(m))
    | AxiomStep(m) => AxiomStep(AxiomStep.drop_caches(m))
    | AlgebriteStep(m) => AlgebriteStep(AlgebriteStep.drop_caches(m))
    };
  };

  let is_missing_step = (sk: step_kind_model): bool => {
    switch (sk) {
    | MissingStep(_) => true
    | _ => false
    };
  };

  let update = (~settings, action: action, model: model) => {
    Updated.(
      switch (action, model) {
      | (SingleStep(a), SingleStep(m)) =>
        let* s = SingleStep.update(~settings, a, m);
        (SingleStep(s): model);
      | (InductionStep(a), InductionStep(m)) =>
        let* s = InductionStep.update(~settings, a, m);
        (InductionStep(s): model);
      | (ForallStep(a), ForallStep(m)) =>
        let* s = ForallStep.update(~settings, a, m);
        (ForallStep(s): model);
      | (MissingStep(a), MissingStep(m)) =>
        let* s = MissingStep.Update.update(~settings, a, m);
        (MissingStep(s): model);
      | (AxiomStep(a), AxiomStep(m)) =>
        let* s = AxiomStep.update(~settings, a, m);
        (AxiomStep(s): model);
      | (AlgebriteStep(a), AlgebriteStep(m)) =>
        let* s = AlgebriteStep.update(~settings, a, m);
        (AlgebriteStep(s): model);
      | (
          SingleStep(_) | InductionStep(_) | ForallStep(_) | MissingStep(_) |
          AxiomStep(_) |
          AlgebriteStep(_),
          _,
        ) =>
        model |> Updated.raise_invalid_action
      }
    );
  };

  let rec calculate =
          (
            ~settings: Calc.t(CoreSettings.t),
            ~hidden: Calc.saved(bool),
            ~exp: Calc.t(Exp.t),
            ~ctx: Calc.t(SemanticCtx.t),
            ~editor: Calc.t(CodeSelectable.Model.t),
            ~info_map: Calc.t(Statics.Map.t),
            ~ana,
            model: model,
          ) =>
    switch (model) {
    | SingleStep(m) =>
      let+ (m, h, e, v) =
        SingleStep.calculate(
          ~settings,
          ~hidden,
          ~exp,
          ~ctx,
          ~editor,
          ~info_map,
          ~ana,
          m,
        );
      (SingleStep(m): model, h, e, v);
    | InductionStep(m) =>
      let+ (m, h, e, v) =
        InductionStep.calculate(
          ~settings,
          ~hidden,
          ~exp,
          ~ctx,
          ~editor,
          ~info_map,
          ~ana,
          m,
        );
      (InductionStep(m): model, h, e, v);
    | ForallStep(m) =>
      let+ (m, h, e, v) =
        ForallStep.calculate(
          ~settings,
          ~hidden,
          ~exp,
          ~ctx,
          ~editor,
          ~info_map,
          ~ana,
          m,
        );
      (ForallStep(m): model, h, e, v);
    | MissingStep(missing_step) =>
      let next_steps =
        missing_step.next_steps
        |> {
          let.calc settings = settings
          and.calc exp = exp
          and.calc ctx = ctx;
          EvaluatorStep.get_status(~settings, exp, SemanticCtx.get_env(ctx));
        };
      let next_step_to_take =
        Calc.Calculated(None)
        |> {
          let.calc (next_steps: EvaluatorStep.status) = next_steps;
          switch (next_steps) {
          | AutoStep(next) => Some(next)
          | AvailableSteps(_) => None
          };
        }
        |> Calc.get_value;
      switch (next_step_to_take) {
      | Some(evalobj) =>
        calculate(
          ~settings,
          ~info_map,
          ~exp=exp |> Calc.make_new,
          ~ctx=ctx |> Calc.make_new,
          SingleStep({
            persistent_evalobj: evalobj |> EvaluatorStep.persist,
            evalobj: Calc.Pending,
            next_exp: Calc.Pending,
          }): model,
          ~hidden,
          ~editor,
          ~ana,
        )
      | None =>
        Some((
          MissingStep(
            MissingStep.Update.calculate(
              ~settings=settings |> Calc.get_value,
              exp,
              info_map,
              ctx,
              next_steps,
              missing_step,
              editor,
            ),
          ),
          Calc.set(false, hidden),
          None,
          Calc.NewValue(
            // TODO: Incremental validity check
            DHExp.fast_equal(
              exp |> Calc.get_value,
              Exp.temp(Atom(Bool(true))),
            )
              ? Some(true)
              : DHExp.fast_equal(
                  exp |> Calc.get_value,
                  Exp.temp(Atom(Bool(false))),
                )
                  ? Some(false) : None,
          ),
        ))
      };
    | AxiomStep(m) =>
      let+ (m, h, e, v) =
        AxiomStep.calculate(
          ~settings,
          ~hidden,
          ~exp,
          ~ctx,
          ~editor,
          ~info_map,
          ~ana,
          m,
        );
      (AxiomStep(m): model, h, e, v);
    | AlgebriteStep(m) =>
      let+ (m, h, e, v) =
        AlgebriteStep.calculate(
          ~settings,
          ~hidden,
          ~exp,
          ~ctx,
          ~editor,
          ~info_map,
          ~ana,
          m,
        );
      (AlgebriteStep(m): model, h, e, v);
    };

  let get_cursor_info = (~inject, ~focus: focus, model: model) =>
    Cursor.(
      switch (focus, model) {
      | (SingleStep(focus), SingleStep(model)) =>
        let+ focus_info =
          SingleStep.get_cursor_info(
            ~inject=x => inject(SingleStep(x): action),
            ~focus,
            model,
          );
        (SingleStep(focus_info): action);
      | (InductionStep(focus), InductionStep(model)) =>
        let+ focus_info =
          InductionStep.get_cursor_info(
            ~inject=x => inject(InductionStep(x): action),
            ~focus,
            model,
          );
        (InductionStep(focus_info): action);
      | (ForallStep(focus), ForallStep(model)) =>
        let+ focus_info =
          ForallStep.get_cursor_info(
            ~inject=x => inject(ForallStep(x): action),
            ~focus,
            model,
          );
        (ForallStep(focus_info): action);
      | (MissingStep(selection), MissingStep(model)) =>
        let+ focus_info =
          MissingStep.Selection.get_cursor_info(
            ~inject=x => inject(MissingStep(x): action),
            ~selection,
            model,
          );
        (MissingStep(focus_info): action);
      | (AxiomStep(focus), AxiomStep(model)) =>
        let+ focus_info =
          AxiomStep.get_cursor_info(
            ~inject=x => inject(AxiomStep(x): action),
            ~focus,
            model,
          );
        (AxiomStep(focus_info): action);
      | (AlgebriteStep(focus), AlgebriteStep(model)) =>
        let+ focus_info =
          AlgebriteStep.get_cursor_info(
            ~inject=x => inject(AlgebriteStep(x): action),
            ~focus,
            model,
          );
        (AlgebriteStep(focus_info): action);
      | (
          SingleStep(_) | InductionStep(_) | ForallStep(_) | MissingStep(_) |
          AxiomStep(_) |
          AlgebriteStep(_),
          _,
        ) => Cursor.empty
      }
    );

  let view_content =
      (
        ~globals: Globals.t,
        ~focus: option(focus),
        ~inject: action => Ui_effect.t(unit),
        ~take_focus: focus => Ui_effect.t(unit),
        ~hide_stepper: Ui_effect.t(unit),
        ~undo: option(Ui_effect.t(unit)),
        ~is_toplevel: bool,
        model: model,
      ) => {
    let f =
      switch (model) {
      | SingleStep(m) =>
        SingleStep.view_content(
          ~focus=
            switch (focus) {
            | Some(SingleStep(f)) => Some(f)
            | _ => None
            },
          ~inject=x => inject(SingleStep(x)),
          ~take_focus=x => take_focus(SingleStep(x)),
          m,
        )
      | InductionStep(m) =>
        InductionStep.view_content(
          ~focus=
            switch (focus) {
            | Some(InductionStep(f)) => Some(f)
            | _ => None
            },
          ~inject=x => inject(InductionStep(x)),
          ~take_focus=x => take_focus(InductionStep(x)),
          m,
        )
      | ForallStep(m) =>
        ForallStep.view_content(
          ~focus=
            switch (focus) {
            | Some(ForallStep(f)) => Some(f)
            | _ => None
            },
          ~inject=x => inject(ForallStep(x)),
          ~take_focus=x => take_focus(ForallStep(x)),
          m,
        )
      | MissingStep(_) => (
          (~globals as _, ~hide_stepper as _, ~undo as _, ~is_toplevel as _) =>
            []
        )
      | AxiomStep(m) =>
        AxiomStep.view_content(
          ~focus=
            switch (focus) {
            | Some(AxiomStep(f)) => Some(f)
            | _ => None
            },
          ~inject=x => inject(AxiomStep(x)),
          ~take_focus=x => take_focus(AxiomStep(x)),
          m,
        )
      | AlgebriteStep(m) =>
        AlgebriteStep.view_content(
          ~focus=
            switch (focus) {
            | Some(AlgebriteStep(f)) => Some(f)
            | _ => None
            },
          ~inject=x => inject(AlgebriteStep(x)),
          ~take_focus=x => take_focus(AlgebriteStep(x)),
          m,
        )
      };
    f(~globals, ~hide_stepper, ~undo, ~is_toplevel);
  };

  let view_justification =
      (
        ~globals: Globals.t,
        ~focus: option(focus),
        ~inject: action => Ui_effect.t(unit),
        ~take_focus: focus => Ui_effect.t(unit),
        ~hide_stepper: Ui_effect.t(unit),
        ~undo: option(Ui_effect.t(unit)),
        ~is_toplevel: bool,
        model: model,
      ) =>
    switch (model) {
    | SingleStep(m) =>
      SingleStep.view_justification(
        ~globals,
        ~focus=
          switch (focus) {
          | Some(SingleStep(f)) => Some(f)
          | _ => None
          },
        ~inject=x => inject(SingleStep(x)),
        ~take_focus=x => take_focus(SingleStep(x)),
        ~hide_stepper,
        ~undo,
        ~is_toplevel,
        m,
      )
    | InductionStep(m) =>
      InductionStep.view_justification(
        ~globals,
        ~focus=
          switch (focus) {
          | Some(InductionStep(f)) => Some(f)
          | Some(_)
          | None => None
          },
        ~inject=x => inject(InductionStep(x)),
        ~take_focus=x => take_focus(InductionStep(x)),
        ~hide_stepper,
        ~undo,
        ~is_toplevel,
        m,
      )
    | ForallStep(m) =>
      ForallStep.view_justification(
        ~globals,
        ~focus=
          switch (focus) {
          | Some(ForallStep(f)) => Some(f)
          | Some(_)
          | None => None
          },
        ~inject=x => inject(ForallStep(x)),
        ~take_focus=x => take_focus(ForallStep(x)),
        ~hide_stepper,
        ~undo,
        ~is_toplevel,
        m,
      )
    | MissingStep(m) =>
      MissingStep.View.view_justification(
        ~globals,
        ~is_toplevel,
        ~hide_stepper,
        ~undo,
        m,
      )
    | AxiomStep(m) =>
      AxiomStep.view_justification(
        ~globals,
        ~focus=
          switch (focus) {
          | Some(AxiomStep(f)) => Some(f)
          | Some(_)
          | None => None
          },
        ~inject=x => inject(AxiomStep(x)),
        ~take_focus=x => take_focus(AxiomStep(x)),
        ~hide_stepper,
        ~undo,
        ~is_toplevel,
        m,
      )
    | AlgebriteStep(m) =>
      AlgebriteStep.view_justification(
        ~globals,
        ~focus=
          switch (focus) {
          | Some(AlgebriteStep(f)) => Some(f)
          | Some(_)
          | None => None
          },
        ~inject=x => inject(AlgebriteStep(x)),
        ~take_focus=x => take_focus(AlgebriteStep(x)),
        ~hide_stepper,
        ~undo,
        ~is_toplevel,
        m,
      )
    };
}

and Stepper: {
  include
    STEPPER with
      type model = step_model and
      type persistent = persistent_step and
      type action = step_action and
      type focus = step_focus;
  let get_validity: step_model => option(bool);
  let this_step_shown: (~settings: CoreSettings.t, step_model) => bool;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = step_model;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = persistent_step;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = step_action;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus = step_focus;

  let init = init_step;

  let rec persist = (model: model): persistent => {
    {
      step_kind: StepKind.persist(model.step_kind),
      next_step: model.next_step |> Option.map(~f=persist),
    };
  };

  let rec unpersist = (p: persistent): model => {
    ...init,
    step_kind: StepKind.unpersist(p.step_kind),
    next_step: p.next_step |> Option.map(~f=unpersist),
  };

  /* A selection belongs to the user, even before a rewrite or assumptions
     box opens. Keep its zipper and the expression whose ids it uses. */
  let selection = (editor: Calc.saved(CodeSelectable.Model.t)) =>
    switch (editor) {
    | Calculated(e)
        when !Haz3lcore.Selection.is_empty(e.editor.state.zipper.selection) =>
      Some(e)
    | Calculated(_)
    | Pending => None
    };

  let rec drop_caches = (model: model): model => {
    let (expr, editor) =
      switch (selection(model.editor)) {
      | None => (Calc.Pending, Calc.Pending)
      | Some(e) => (
          model.expr,
          Calc.Calculated(CodeWithStatics.Model.drop_caches(e)),
        )
      };
    {
      ...init,
      expr,
      editor,
      step_kind: StepKind.drop_caches(model.step_kind),
      next_step: Option.map(~f=drop_caches, model.next_step),
    };
  };

  let get_validity = (model: model) =>
    model.proof_validity
    |> Calc.get_saved_exc(
         ~print="get_validity called before calculate on stepper",
       );

  /* A refused algebra step keeps its continuation for the next edit.
     The continuation has no current goal, so only persistence sees it. */
  let refused = (kind: step_kind_model) =>
    switch (kind) {
    | AlgebriteStep({ next_exp: Calculated(None), _ }) => true
    | AlgebriteStep(_)
    | SingleStep(_)
    | AxiomStep(_)
    | MissingStep(_)
    | InductionStep(_)
    | ForallStep(_) => false
    };

  let active_next = (step: step_model) =>
    refused(step.step_kind) ? None : step.next_step;

  /* whether a trace shows [model]'s step: the current one always, earlier
     ones with history on (skipped ones only while those show too) */
  let this_step_shown = (~settings: CoreSettings.t, model: model): bool =>
    StepKind.is_missing_step(model.step_kind)
    || refused(model.step_kind)
    || settings.evaluation.stepper_history
    && (
      model.hidden != Calc.Calculated(true)
      || settings.evaluation.show_hidden_steps
    );

  let rec update =
          (~settings, action: step_action, model: step_model)
          : Updated.t(step_model) => {
    Updated.(
      switch (action, model.step_kind, active_next(model)) {
      | (Resize(width), _, _) =>
        /* A width changes this step’s presentation only. Its expression,
           subsequent steps and the proof decisions stay in the trace. */
        width == model.width
          ? return_quiet(model)
          : return_quiet(
              ~recalculate=true,
              {
                ...model,
                width,
                editor: Calc.Pending,
              },
            )
      | (EditorAction(ea), _, _) =>
        switch (model.editor) {
        | Calc.Pending => model |> raise_invalid_action
        | Calc.Calculated(editor) =>
          let* new_editor =
            CodeSelectable.Update.update(~settings, ea, editor);
          {
            ...model,
            editor: Calc.Calculated(new_editor),
          };
        }
      | (NextStep(a), _, Some(ns)) =>
        let* new_next_step = update(~settings, a, ns);
        {
          ...model,
          next_step: Some(new_next_step),
        };
      | (NextStep(_), _, None) => model |> raise_invalid_action
      | (RemoveStep, _, _) =>
        {
          ...model,
          step_kind: MissingStep(MissingStep.Model.init),
          next_step: None,
        }
        |> return
      | (StepForward(idx), MissingStep(ms), _) =>
        let msns =
          ms.next_steps
          |> Calc.get_saved_exc(~print="StepForward")
          |> (
            fun
            | AutoStep(_) => []
            | AvailableSteps(msns) => msns
          );
        switch (List.nth(msns, idx)) {
        | Some(evalobj) =>
          {
            ...model,
            step_kind:
              SingleStep({
                persistent_evalobj: evalobj |> EvaluatorStep.persist,
                evalobj: Calc.Calculated(evalobj),
                next_exp: Calc.Pending,
              }),
          }
          |> return
        | None => model |> raise_invalid_action
        };
      | (StepForward(_), _, _) => model |> raise_invalid_action
      | (AddInduction(exp), MissingStep(_), _) =>
        {
          ...model,
          step_kind: InductionStep(InductionStep.init(~exp?, ())),
        }
        |> return
      | (AddInduction(_), _, _) => model |> raise_invalid_action
      | (AddForall, MissingStep(_), _) =>
        {
          ...model,
          step_kind: ForallStep(ForallStep.init(init)),
        }
        |> return
      | (AddForall, _, _) => model |> raise_invalid_action
      | (
          AddAxiomStep(name, at_idx, at_exp, direction, equality),
          MissingStep(_),
          _,
        ) =>
        {
          ...model,
          step_kind:
            AxiomStep({
              name,
              at_idx,
              at_exp,
              direction,
              equality,
              next_exp: Calc.Pending,
            }),
        }
        |> return
      | (AddAxiomStep(_, _, _, _, _), _, _) => model |> raise_invalid_action
      | (AddAlgebriteStep(at_idx, at_exp, with_exp), MissingStep(_), _) =>
        {
          ...model,
          step_kind:
            AlgebriteStep({
              at_idx,
              at_exp,
              with_exp,
              next_exp: Calc.Pending,
            }),
        }
        |> return
      | (AddAlgebriteStep(_, _, _), _, _) => model |> raise_invalid_action
      | (StepKindAction(sk_action), _, _) =>
        let* new_step_kind =
          StepKind.update(~settings, sk_action, model.step_kind);
        {
          ...model,
          step_kind: new_step_kind,
        };
      }
    );
  };

  let rec calculate =
          (
            ~settings: Calc.t(CoreSettings.t),
            ~exp as expr: Calc.t(Exp.t),
            ~ctx: Calc.t(SemanticCtx.t),
            ~ana: Calc.t(Typ.t),
            {
              expr: saved_expr,
              width,
              editor,
              step_kind,
              next_step,
              hidden,
              proof_validity,
              editor_info_map: info_map,
            }: step_model,
          )
          : (step_model, Calc.t(Exp.t), Calc.t(option(bool))) => {
    /* The steps before this one may have been calculated again and come to the
       same expression with new ids. Keep the saved one, also on later passes:
       its ids are those in the editor, whose selection then survives. */
    let expr =
      switch (saved_expr, expr) {
      | (Calculated(saved), OldValue(_)) => Calc.OldValue(saved)
      | (Calculated(saved), NewValue(e))
          when Exp.fast_equal_with_annotations(e, saved) =>
        Calc.OldValue(saved)
      | (Calculated(_), NewValue(_))
      | (Pending, OldValue(_) | NewValue(_)) => expr
      };
    /* A new scope can change how the same expression is printed. */
    let preserve =
      switch (selection(editor), expr) {
      | (Some(old), OldValue(_)) => Some(old.editor.state.zipper)
      | _ => None
      };
    /* Reprint a dropped editor before StepKind looks up its selection.
       A selection update can mark real syntax old too. Only the shared
       placeholder lacks the program's pieces. */
    let editor =
      (
        switch (editor) {
        | Calculated(e)
            when
              phys_equal(
                e.editor.syntax,
                Lazy.force(CodeWithStatics.Model.stale_syntax),
              ) => Calc.Pending
        | _ => editor
        }
      )
      |> {
        let.calc settings = settings
        and.calc expr = expr
        and.calc scope = ctx
        and.calc _ana = ana;
        expr
        |> CodeWithStatics.Model.mk_from_exp(
             ~ctx=SemanticCtx.get_ctx(scope),
             ~preserve?,
             ~settings,
             ~width,
             ~root=Exp,
           );
      };
    let info_map =
      info_map
      |> {
        let.calc (editor: CodeSelectable.Model.t) = editor;
        editor.statics.info_map;
      };
    let (step_kind, hidden, next_expr, inner_validity) =
      StepKind.calculate(
        ~settings,
        ~ctx,
        ~exp=expr,
        ~hidden,
        ~editor,
        ~info_map,
        ~ana,
        step_kind,
      )
      |> Option.value_or_thunk(~default=() =>
           MissingStep(MissingStep.Model.init)
           |> StepKind.calculate(
                ~settings,
                ~ctx,
                ~exp=expr,
                ~hidden,
                ~editor,
                ~info_map,
                ~ana,
              )
           |> Option.value_exn
         );
    let (next_step, last_expr, next_validity) =
      switch (next_expr) {
      | Some(next_expr) =>
        let next_step = Option.value(~default=init, next_step);
        let (next_step, last_expr, next_validity) =
          calculate(~settings, ~exp=next_expr, ~ctx, ~ana, next_step);
        (Some(next_step), last_expr, next_validity);
      | None => (refused(step_kind) ? next_step : None, expr, inner_validity)
      };

    let proof_validity =
      proof_validity
      |> {
        let.calc next_validity = next_validity
        and.calc inner_validity = inner_validity;
        switch (next_validity, inner_validity) {
        | (Some(true), Some(true)) => Some(true)
        | (Some(false), Some(false)) => Some(false)
        | _ => None
        };
      };

    /* re-analyze a step's editor only when it, or what it shows, changed:
       every step re-analyzed on every pass made each click cost the whole
       trace's statics, several times over */
    let is_edited =
      Calc.is_new(editor)
      || Calc.is_new(expr)
      || Calc.is_new(settings)
      || Calc.is_new(ctx)
      || Calc.is_new(ana);
    /* The expression is already elaborated, so its operators and literals are
       decided. A theorem's context comes from the program's and has its use
       mode, which would decide them again. */
    let elaborated_ctx =
      Ctx.set_use_mode(Calc.get_value(ctx) |> SemanticCtx.get_ctx, None);
    let editor =
      CodeSelectable.Update.calculate(
        ~is_dynamic_term=true,
        ~settings=Calc.get_value(settings),
        ~is_edited,
        ~ctx=elaborated_ctx,
        ~dynamics=Dynamics.Map.empty,
        ~ana=Calc.get_value(ana),
        ~stitch=_ => Calc.get_value(expr),
        Calc.get_value(editor),
      );

    (
      {
        width,
        expr: expr |> Calc.save,

        editor: Calc.Calculated(editor),
        step_kind,
        next_step,
        hidden: hidden |> Calc.save,
        proof_validity: proof_validity |> Calc.save,
        editor_info_map: info_map |> Calc.save,
      },
      last_expr,
      proof_validity,
    );
  };

  let rec get_cursor_info =
          (~inject, ~focus: step_focus, model: step_model)
          : Cursor.cursor(step_action) => {
    Cursor.(
      switch (focus, model.step_kind, active_next(model)) {
      | (StepKindFocus(sk), skm, _) =>
        let+ ci =
          StepKind.get_cursor_info(
            ~inject=x => inject(StepKindAction(x)),
            ~focus=sk,
            skm,
          );
        StepKindAction(ci);
      | (Here(a), _, _) =>
        let+ ci =
          StepperEditor.Selection.get_cursor_info(
            ~inject=x => inject(EditorAction(x)),
            ~selection=a,
            model.editor |> Calc.get_saved_exc(~print="Step editor selection"),
          );
        EditorAction(ci);
      | (Next(a), _, Some(next_step)) =>
        let+ ci =
          get_cursor_info(
            ~inject=x => inject(NextStep(x): action),
            ~focus=a,
            next_step,
          );
        NextStep(ci);
      | (Next(_), _, None) => Cursor.empty
      }
    );
  };

  let rec view_step =
          (
            ~globals: Globals.t,
            ~take_focus: step_focus => Ui_effect.t(unit),
            ~inject: step_action => Ui_effect.t(unit),
            ~hide_stepper: Ui_effect.t(unit),
            ~focus: option(step_focus),
            ~is_toplevel: bool=false,
            ~undo: option(Ui_effect.t(unit)),
            model: step_model,
          ) => {
    let is_skipped_step = model.hidden == Calc.Calculated(true);
    let current_step =
      if (!this_step_shown(~settings=globals.settings.core, model)) {
        [];
      } else {
        let taken_steps =
          switch (model.step_kind) {
          | SingleStep(m) => [
              m.evalobj
              |> Calc.get_saved_exc(~print="SingleStep")
              |> EvaluatorStep.get_step_id,
            ]
          | AxiomStep(m) => [m.at_exp |> Exp.rep_id]
          | _ => []
          };
        let next_steps =
          switch (model.step_kind) {
          | MissingStep(m) =>
            m.next_steps
            |> Calc.get_saved_exc(~print="next_steps")
            |> (
              fun
              | AutoStep(_) => []
              | AvailableSteps(steps) => steps
            )
            |> List.map(~f=step => step |> EvaluatorStep.get_step_id)
          | _ => []
          };
        let selected_id =
          switch (model.step_kind) {
          | MissingStep(m) =>
            m.selected_id |> Calc.get_saved_opt |> Option.join
          | _ => None
          };
        let refls =
          switch (model.step_kind) {
          | MissingStep(m) when globals.settings.core.evaluation.enable_proof =>
            m.refls
            |> Calc.get_saved_exc(~print="refls")
            |> List.map(~f=Exp.rep_id)
          | _ => []
          };
        let code = model.editor |> Calc.get_saved_exc(~print="Editor");
        let editor =
          StepperEditor.View.view(
            ~globals,
            ~signal=
              fun
              | MakeActive => take_focus(Here())
              | TakeStep(int) => inject(StepForward(int))
              | Refl(int) => {
                  let refl_exps =
                    switch (model.step_kind) {
                    | MissingStep(m) =>
                      m.refls |> Calc.get_saved_exc(~print="refls")
                    | _ => []
                    };
                  let from_exp = List.nth_exn(refl_exps, int);
                  inject(
                    AddAxiomStep(
                      "reflexivity",
                      ProofHacks.exp_idx(
                        from_exp,
                        model.expr |> Calc.get_saved_exc(~print="expr"),
                      ),
                      from_exp,
                      Direction.Right,
                      "Reflexive(==)",
                    ),
                  );
                },
            ~inject=
              fun
              /* A step owns its own selection. With none left to clear,
                 Escape belongs to the drawer around it. */
              | Unselect
                  when
                    !is_toplevel
                    && Haz3lcore.Selection.is_empty(
                         code.editor.state.zipper.selection,
                       ) => hide_stepper
              | x => inject(EditorAction(x)),
            ~selected=
              switch (focus) {
              | Some(Here(_)) => true
              | _ => false
              },
            ~selected_id,
            ~overlays=
              switch (model.step_kind) {
              | MissingStep(m)
                  when globals.settings.core.evaluation.enable_proof =>
                MissingStep.View.view_overlay(
                  ~globals,
                  ~info_map=
                    model.editor_info_map
                    |> Calc.get_saved_exc(~print="info_map"),
                  ~inject=x => inject(StepKindAction(MissingStep(x))),
                  ~selected=
                    switch (focus) {
                    | Some(StepKindFocus(MissingStep(s))) => Some(s)
                    | _ => None
                    },
                  ~signal=
                    fun
                    | HideStepper => hide_stepper
                    | MakeActive(s) =>
                      take_focus(StepKindFocus(MissingStep(s)))
                    | AddForall => inject(AddForall)
                    | AddInduction(exp) => inject(AddInduction(exp))
                    | AddAxiomStep(name, idx, e1, dir, eq) =>
                      inject(AddAxiomStep(name, idx, e1, dir, eq))
                    | AddAlgebriteStep(idx, e1, e2) =>
                      inject(AddAlgebriteStep(idx, e1, e2))
                    | TakeStep(i) => inject(StepForward(i))
                    | Refl(i) => {
                        let refl_exps =
                          switch (model.step_kind) {
                          | MissingStep(m) =>
                            m.refls |> Calc.get_saved_exc(~print="refls")
                          | _ => []
                          };
                        let from_exp = List.nth_exn(refl_exps, i);
                        inject(
                          AddAxiomStep(
                            "reflexivity",
                            ProofHacks.exp_idx(
                              from_exp,
                              model.expr |> Calc.get_saved_exc(~print="expr"),
                            ),
                            from_exp,
                            Direction.Right,
                            "Reflexive(==)",
                          ),
                        );
                      },
                  ~editor=code,
                  m,
                )
              | _ => []
              },
            StepperEditor.Model.{
              editor: code,
              taken_steps,
              next_steps,
              refls,
            },
          );
        let justification =
          if (refused(model.step_kind)) {
            WebUtil.div_c(
              "stepper-controls",
              [
                WebUtil.Node.text("Algebra cannot verify this step"),
                Widgets.button(
                  Icons.trash,
                  _ => inject(RemoveStep),
                  ~tooltip="Remove step",
                ),
              ],
            );
          } else {
            StepKind.view_justification(
              ~globals: Globals.t,
              ~take_focus=f => take_focus(StepKindFocus(f)),
              ~hide_stepper,
              ~inject=a => inject(StepKindAction(a)),
              ~is_toplevel,
              ~focus=
                switch (focus) {
                | Some(StepKindFocus(sk)) => Some(sk)
                | _ => None
                },
              ~undo,
              model.step_kind,
            );
          };
        let step_content =
          StepKind.view_content(
            ~globals,
            ~take_focus=f => take_focus(StepKindFocus(f)),
            ~hide_stepper,
            ~inject=a => inject(StepKindAction(a)),
            ~focus=
              switch (focus) {
              | Some(StepKindFocus(sk)) => Some(sk)
              | _ => None
              },
            ~is_toplevel,
            ~undo,
            model.step_kind,
          );
        WebUtil.[
          Node.div(
            ~attrs=
              [Attr.class_("step-border")]
              @ (is_skipped_step ? [Attr.class_("hidden")] : []),
            [
              WebUtil.div_c(
                "step-display",
                [
                  div_c("equiv", [Node.text("≡")]),
                  Node.div(
                    ~attrs=[
                      Attr.class_("step-output"),
                      Attr.on_pointerdown_js_of_ocaml(e => {
                        Haz3lcore.ProbeProj.ResizeCursor.start(
                          ~drawer=true, e, w =>
                          inject(Resize(w))
                        );
                        Ui_effect.Ignore;
                      }),
                      Attr.on_pointerup_js_of_ocaml(
                        Haz3lcore.ProbeProj.ResizeCursor.release,
                      ),
                      Attr.on_mousemove_js_of_ocaml(
                        Haz3lcore.ProbeProj.ResizeCursor.move,
                      ),
                    ],
                    [editor],
                  ),
                  justification,
                ],
              ),
            ]
            @ step_content,
          ),
        ];
      };
    let next_step =
      Option.map(
        ~f=
          view_step(
            ~globals,
            ~is_toplevel,
            ~take_focus=f => take_focus(Next(f)),
            ~hide_stepper,
            ~inject=x => inject(NextStep(x)),
            ~focus=
              switch (focus) {
              | Some(Next(s)) => Some(s)
              | _ => None
              },
            ~undo=
              if (model.hidden |> Calc.get_saved_exc(~print="hidden")) {
                undo;
              } else {
                Some(inject(RemoveStep));
              },
          ),
        active_next(model),
      )
      |> Option.value(~default=[]);
    current_step @ next_step;
  };

  let view =
      (
        ~globals: Globals.t,
        ~take_focus: step_focus => Ui_effect.t(unit),
        ~inject: step_action => Ui_effect.t(unit),
        ~hide_stepper: Ui_effect.t(unit),
        ~focus: option(step_focus),
        ~is_toplevel: bool,
        root_step,
      ) => {
    WebUtil.[
      Node.div(
        ~attrs=[Attr.classes(["stepper", "cell-result"])],
        view_step(
          ~globals,
          ~take_focus,
          ~hide_stepper,
          ~inject,
          ~focus,
          ~is_toplevel,
          ~undo=None,
          root_step,
        ),
      ),
    ];
  };
};
