open Util;
open Language;
open StepInterface;
open OptUtil.Syntax;
open Calc.Syntax;

/* Types are defined outside the functor to make it
   easier to use them in other files. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type model'('stepper) = {
  at_idx: int,
  at_exp: Exp.t,
  with_exp: Exp.t,
  next_exp: Calc.saved(option(Exp.t)),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent'('stepper) = {
  at_idx: int,
  at_exp: Exp.t,
  with_exp: Exp.t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type action'('step) =
  |;

[@deriving (show({ with_path: false }), sexp, yojson)]
type focus'('step) =
  |;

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

  let persist = (model: model): persistent => {
    {
      at_idx: model.at_idx,
      at_exp: model.at_exp,
      with_exp: model.with_exp,
    };
  };

  let unpersist = (p: persistent): model => {
    {
      at_idx: p.at_idx,
      at_exp: p.at_exp,
      with_exp: p.with_exp,
      next_exp: Calc.Pending,
    };
  };

  let drop_caches = (model: model): model => {
    ...model,
    next_exp: Calc.Pending,
  };

  let update = (~settings as _: Settings.t, action: action, _model: model) =>
    switch (action) {
    | _ => .
    };

  let calculate =
      (
        ~settings as _: Calc.t(CoreSettings.t),
        ~hidden: Calc.saved(bool),
        ~exp: Calc.t(Exp.t),
        ~ctx: Calc.t(SemanticCtx.t),
        ~editor as _: Calc.t(CodeSelectable.Model.t),
        ~info_map as _,
        ~ana as _,
        model: model,
      ) => {
    let { at_idx, at_exp, with_exp, next_exp } = model;
    let next_exp =
      next_exp
      |> {
        let.calc exp = exp
        and.calc ctx = ctx;
        let* e = ProofHacks.nth_exp(at_exp, at_idx, exp);
        /* A saved step can predate this check or outlive its goal. */
        switch (
          RewriteChecker.check_rewrite(
            ~ctx,
            ~goal=exp,
            ~from_=e,
            ~to_=with_exp,
          )
        ) {
        | Valid =>
          Some(ProofHacks.replace_exp_id(e |> DHExp.rep_id, exp, with_exp))
        | Refused(_) => None
        };
      };
    /* None here is a checked refusal. Returning None from calculate
       instead would discard this step and the rest of the proof. */
    let next = Calc.to_option(next_exp);
    let validity =
      Option.is_some(next)
        ? Calc.OldValue(Some(true)) : Calc.NewValue(None);
    Some((
      {
        ...model,
        next_exp: Calc.save(next_exp),
      },
      hidden |> Calc.set(false),
      next,
      validity,
    ));
  };

  let get_cursor_info = (~inject as _, ~focus: focus, _model: model) =>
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
        _m: model,
      ) =>
    WebUtil.Node.text("algebra");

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
