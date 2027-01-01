open Util;
open Language;
open StepInterface;
open OptUtil.Syntax;
open Calc.Syntax;

/* Types are defined outside the module to make it
   easier to use them in other files. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type model'('stepper) = {
  // Constant
  persistent_evalobj: EvaluatorStep.persistent,
  // Calculated
  evalobj: Calc.saved(EvaluatorStep.step),
  next_exp: Calc.saved(Exp.t),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent'('stepper) = EvaluatorStep.persistent;

[@deriving (show({ with_path: false }), sexp, yojson)]
type action'('step) =
  |;

[@deriving (show({ with_path: false }), sexp, yojson)]
type focus'('step) =
  |;

/* A step's label. The names it binds are code. If they are too long for the
   line, they pop up over the steps below, on hover or keyboard focus. */
let justification_view = (kind: Transition.step_kind) => {
  let Transition.{ label, names, names_fit, heading } =
    Transition.stepper_justification(kind);
  let text = WebUtil.Node.text;
  switch (names) {
  | [] => text(label)
  | [_, ..._] when names_fit =>
    WebUtil.Node.div([
      text(label),
      ...names
         |> List.map(~f=x => WebUtil.span_c("substituted-var", [text(x)]))
         |> List.intersperse(~sep=text(", ")),
    ])
  | [_, ..._] =>
    WebUtil.(
      Node.div(
        ~attrs=[clss(["stepper-justification"]), Attr.tabindex(0)],
        [
          span_c("substitutions-hint", [text(label ++ "...")]),
          div_c(
            "substitutions-popup",
            [
              div_c("substitutions-label", [text(heading)]),
              ...List.map(
                   ~f=x => div_c("substituted-var", [text(x)]),
                   names,
                 ),
            ],
          ),
        ],
      )
    )
  };
};

/* The methods in this file, like the other step files, are
   parameterized by a Stepper module that implements the
   stepper interface. This allows us to use steppers inside
   steps inside steppers. The lines below can be copied as
   boilerplate to other steps.*/
module F =
       (Stepper: STEPPER)

         : (
           STEP with
             type model = model'(Stepper.model) and
             type persistent = persistent'(Stepper.persistent) and
             type action = action'(Stepper.action) and
             type focus = focus'(Stepper.focus)
       ) => {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = model'(Stepper.model);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = persistent'(Stepper.persistent);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = action'(Stepper.action);
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus = focus'(Stepper.focus);

  let persist = (model: model) => {
    model.persistent_evalobj;
  };

  let unpersist = (p: persistent) => {
    {
      persistent_evalobj: p,
      evalobj: Calc.Pending,
      next_exp: Calc.Pending,
    };
  };

  let drop_caches = (model: model): model => {
    persistent_evalobj: model.persistent_evalobj,
    evalobj: Calc.Pending,
    next_exp: Calc.Pending,
  };

  let update = (~settings as _: Settings.t, action: action, _model: model) =>
    switch (action) {
    | _ => .
    };

  let calculate =
      (
        ~settings: Calc.t(CoreSettings.t),
        ~hidden: Calc.saved(bool),
        ~exp: Calc.t(Exp.t),
        ~ctx: Calc.t(SemanticCtx.t),
        ~editor as _: Calc.t(CodeSelectable.Model.t),
        ~info_map as _,
        ~ana as _,
        model: model,
      ) => {
    let { persistent_evalobj, evalobj, next_exp } = model;
    let* hidden_and_eo =
      Calc.saved_pair((hidden, evalobj))
      |> Calc.map_saved(Option.some)
      |> {
        let.calc settings = settings
        and.calc exp = exp
        and.calc ctx = ctx;
        let+ (filter_action, eo) =
          EvaluatorStep.refresh_step(
            ~settings,
            exp,
            SemanticCtx.get_env(ctx),
            persistent_evalobj,
          );
        let hidden =
          switch (filter_action) {
          | FilterAction.Step => false
          | FilterAction.Eval => true
          };
        (hidden, eo);
      }
      |> Calc.to_option;
    let (hidden, evalobj) = Calc.to_pair(hidden_and_eo);
    let+ next_exp =
      next_exp
      |> Calc.map_saved(Option.some)
      |> {
        let.calc evalobj = evalobj;
        EvaluatorStep.take_step(evalobj);
      }
      |> Calc.to_option;
    (
      {
        persistent_evalobj,
        evalobj: evalobj |> Calc.save,
        next_exp: next_exp |> Calc.save,
      },
      hidden,
      Some(next_exp),
      Calc.OldValue(Some(true)),
    );
  };

  let get_cursor_info =
      (
        ~inject as _: action => Ui_effect.t(unit),
        ~focus: focus,
        _model: model,
      ) =>
    switch (focus) {
    | _ => .
    };

  let view_justification =
      (
        ~globals as _: Globals.t,
        ~focus as _: option(focus),
        ~inject as _: action => Ui_effect.t(unit),
        ~take_focus as _: focus => Ui_effect.t(unit),
        ~hide_stepper as _: Ui_effect.t(unit),
        ~undo as _: option(Ui_effect.t(unit)),
        ~is_toplevel as _: bool,
        m: model,
      ) =>
    m.evalobj
    |> Calc.get_saved_exc(~print="EvaluatorStep not calculated")
    |> EvaluatorStep.get_step_kind
    |> justification_view;

  let view_content =
      (
        ~globals as _: Globals.t,
        ~focus as _: option(focus),
        ~inject as _: action => Ui_effect.t(unit),
        ~take_focus as _: focus => Ui_effect.t(unit),
        ~hide_stepper as _: Ui_effect.t(unit),
        ~undo as _: option(Ui_effect.t(unit)),
        ~is_toplevel as _: bool,
        _model: model,
      ) =>
    [];
};
